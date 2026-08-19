package io.github.khanr1.tedscraper
package ted

import cats.effect.kernel.Temporal
import cats.syntax.all.*
import fs2.Stream
import io.circe.{Decoder, Json}
import org.http4s.{EntityDecoder, MediaRange, Method, Request, Uri}
import org.http4s.circe.*
import org.http4s.client.{Client, UnexpectedStatus}
import org.http4s.client.dsl.Http4sClientDsl
import org.typelevel.log4cats.Logger

import scala.concurrent.duration.*

import io.github.khanr1.tedscraper.repositories.TedClient

/** `TedClient[F]` over the public TED Search API
  * (`api.ted.europa.eu/v3/notices/search`, no authentication) and the
  * per-notice XML endpoint (`ted.europa.eu/en/notice/{id}/xml`). Both endpoints
  * and their exact request/response shapes were verified live against the real
  * API before this was written — see the sync plan for the raw `curl` results,
  * in particular that search pagination is driven by `iterationNextToken`, not
  * an incrementing page number.
  */
final class TedApiClient[F[_]: Temporal: Logger](client: Client[F])
    extends TedClient[F]
    with Http4sClientDsl[F]:

  private val searchUri =
    Uri.unsafeFromString("https://api.ted.europa.eu/v3/notices/search")

  // publication-number as observed from the live API is always e.g. "565605-2026" (digits-digits).
  // Validated here, at the external-API boundary, since it's used downstream to build both a
  // filesystem path (FileNoticeArchive.pathFor) and a URL (fetchXml) — reject anything else rather
  // than trust it unsanitized.
  private val validPublicationNumber = "^[0-9]+-[0-9]+$".r

  private def searchRequest(query: String, token: Option[String]): Json =
    val base = Json.obj(
      "query" -> Json.fromString(query),
      "fields" -> Json.arr(Json.fromString("publication-number")),
      "limit" -> Json.fromInt(100),
      "scope" -> Json.fromString("ALL"),
      "paginationMode" -> Json.fromString("ITERATION")
    )
    token.fold(base)(t =>
      base.deepMerge(Json.obj("iterationNextToken" -> Json.fromString(t)))
    )

  // total, not Option[Int] narrowed further: defaults to Int.MaxValue when the field is absent from
  // a response, so a missing total simply disables the early-stop check below rather than failing —
  // pagination then falls back to the nextToken-only behavior this replaces as its primary guard.
  private case class SearchPage(
      publicationNumbers: List[String],
      nextToken: Option[String],
      total: Int
  )

  private val pageDecoder: Decoder[SearchPage] = Decoder.instance { c =>
    for
      // Option, not List, in case a terminal/empty page omits the field entirely rather than
      // sending "notices": [].
      ids <- c.downField("notices").as[Option[List[Json]]].map(_.getOrElse(Nil))
      pubs <- ids.traverse(_.hcursor.downField("publication-number").as[String])
      token <- c.downField("iterationNextToken").as[Option[String]]
      total <- c.downField("totalNoticeCount").as[Option[Int]]
    yield SearchPage(pubs, token, total.getOrElse(Int.MaxValue))
  }

  private def fetchPage(query: String, token: Option[String]): F[SearchPage] =
    val req = Method.POST(searchRequest(query, token), searchUri)
    client.expect[Json](req).flatMap { json =>
      pageDecoder.decodeJson(json) match
        case Right(page) => page.pure[F]
        case Left(err) =>
          Temporal[F].raiseError(
            new Exception(
              s"Could not decode TED search response: ${err.message}"
            )
          )
    }

  // Safety cap, not an expected limit: at 100 results/page this is 10M notices, far beyond
  // anything a real query returns — guards only against a pathological API bug (e.g. echoing back
  // the same iterationNextToken forever) turning into an unbounded loop with no other signal.
  private val maxPages = 100_000

  def search(query: String): Stream[F, String] =
    // Two stopping conditions, not one: an absent iterationNextToken (the documented signal), and
    // having now seen totalNoticeCount results (a defensive backstop). The backstop is load-bearing,
    // not paranoia — confirmed live against the real API that for at least one real query, the token
    // never goes absent at all: after the last real page it wraps back around and re-serves the same
    // results again from the start, forever, rather than signalling completion. Without the total
    // check that becomes an infinite loop (bounded only by maxPages, i.e. 100,000 redundant requests).
    def loop(
        token: Option[String],
        seenSoFar: Int,
        pagesLeft: Int
    ): Stream[F, String] =
      if pagesLeft <= 0 then
        Stream.exec(
          Logger[F].warn(
            s"TED search pagination exceeded $maxPages pages; stopping"
          )
        )
      else
        Stream.eval(fetchPage(query, token)).flatMap { page =>
          val validated = Stream.evalSeq(page.publicationNumbers.filterA {
            case validPublicationNumber() => true.pure[F]
            case other =>
              Logger[F]
                .warn(
                  s"Ignoring unexpected publication-number from TED search: '$other'"
                )
                .as(false)
          })
          val seenNow = seenSoFar + page.publicationNumbers.size
          (page.nextToken, seenNow >= page.total) match
            case (_, true) => validated
            case (Some(t), false) =>
              validated ++ loop(Some(t), seenNow, pagesLeft - 1)
            case (None, false) => validated
        }
    loop(None, 0, maxPages)

  // client.expect[A] derives the request's Accept header from EntityDecoder[F, A].consumes, and the
  // default EntityDecoder[F, String] consumes `text/*`. This route serves `application/xml`, so the
  // origin was correctly refusing every fetch with 406 Not Acceptable — the status means exactly what
  // it says, it was never a disguised rate limit. Confirmed live on the same notice ids at the same
  // moment: `Accept: text/*` -> 406, `Accept: */*` -> 200, `Accept: application/xml` -> 200.
  //
  // (What made this look intermittent rather than total: TED's edge caches a notice once anything has
  // fetched it with an acceptable Accept, and subsequent `text/*` requests are then served from that
  // cache instead of being re-negotiated. So a notice someone had already pulled would succeed, which
  // reads as random failure until you test a cold one.)
  //
  // Widening the media range to `*/*` is the whole fix: it only changes what `expect` advertises in
  // Accept — the body is still decoded as text, non-strictly, exactly as before.
  private given xmlAsText: EntityDecoder[F, String] =
    EntityDecoder.decodeBy(MediaRange.`*/*`)(
      EntityDecoder.text[F].decode(_, strict = false)
    )

  // Separate from the above, and genuinely server-side: TED publishes a per-IP fair-use limit of 600
  // downloads per 6 minutes and answers 429 once it's exceeded — reproduced with plain curl, so it's
  // client-agnostic. A single short backoff recovered every rejected request in testing, so retrying
  // beats trying to guess a delay that's always inside the limiter's current window.
  //
  // 406 is deliberately not retried any more: it means the Accept header didn't match what the origin
  // serves, which waiting cannot fix. Retrying it only masked the bug above as a rate limit.
  private val maxFetchRetries = 2
  private val retryBackoff = 2.seconds

  def fetchXml(publicationNumber: String): F[String] =
    val uri = Uri.unsafeFromString(
      s"https://ted.europa.eu/en/notice/$publicationNumber/xml"
    )
    def attempt(retriesLeft: Int): F[String] =
      client.expect[String](Request[F](Method.GET, uri)).recoverWith {
        case UnexpectedStatus(status, _, _)
            if status.code == 429 && retriesLeft > 0 =>
          Temporal[F].sleep(retryBackoff) *> attempt(retriesLeft - 1)
      }
    attempt(maxFetchRetries)
