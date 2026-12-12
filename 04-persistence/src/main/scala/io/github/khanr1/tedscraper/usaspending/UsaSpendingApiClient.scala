package io.github.khanr1.tedscraper
package usaspending

import cats.effect.kernel.Temporal
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import org.http4s.{EntityDecoder, MediaRange, Method, Request, Uri}
import org.http4s.circe.*
import org.http4s.client.{Client, UnexpectedStatus}
import org.http4s.client.dsl.Http4sClientDsl
import org.typelevel.log4cats.Logger

import scala.concurrent.duration.*

import io.github.khanr1.tedscraper.repositories.{UsAwardRef, UsaSpendingClient}

/** `UsaSpendingClient[F]` over the public USAspending API (`api.usaspending.gov`, no key).
  * Verified against the live API:
  *
  *   - `POST /api/v2/search/spending_by_award/` with a `keywords` filter matches any of the
  *     keywords (they are OR-ed, and stemmed: `cryostat` also finds `cryostats`); each must be at
  *     least three characters. Results come 100 to a page, until `page_metadata.hasNext` is false.
  *     With no `time_period` the search covers everything it can (from 2007-10-01).
  *   - award types `A`–`D` are the contracts (BPA call, purchase order, delivery order,
  *     definitive contract); the contracts they are placed under are a different type and are
  *     not fetched, so an order is never counted together with its parent.
  *   - `GET /api/v2/awards/<generated_unique_award_id>/` is the full record of one award.
  */
final class UsaSpendingApiClient[F[_]: Temporal: Logger](
    client: Client[F],
    baseUri: Uri = UsaSpendingApiClient.defaultBaseUri
) extends UsaSpendingClient[F]
    with Http4sClientDsl[F]:

  // The API's routes end with a slash.
  private def route(segments: String*): Uri =
    val uri = segments.foldLeft(baseUri / "api" / "v2")(_ / _)
    uri.withPath(uri.path.addEndsWithSlash)

  private val searchUri = route("search", "spending_by_award")

  private def awardUri(awardId: String): Uri = route("awards", awardId)

  private val contractTypes = List("A", "B", "C", "D")
  private val pageSize = 100

  // The search is backed by an index that pages to a limited depth; well beyond what the keyword
  // lists used here return. Reaching the cap is reported, not silently truncated.
  private val maxPages = 200

  private def searchRequest(keywords: List[String], page: Int): Json =
    Json.obj(
      "filters" -> Json.obj(
        "keywords" -> Json.fromValues(keywords.map(Json.fromString)),
        "award_type_codes" -> Json.fromValues(contractTypes.map(Json.fromString))
      ),
      "fields" -> Json.arr(Json.fromString("Award ID"), Json.fromString("Last Modified Date")),
      "limit" -> Json.fromInt(pageSize),
      "page" -> Json.fromInt(page),
      // A fixed order, so that pages do not overlap.
      "sort" -> Json.fromString("Award ID"),
      "order" -> Json.fromString("asc")
    )

  private case class SearchPage(refs: List[UsAwardRef], hasNext: Boolean)

  private def fetchPage(keywords: List[String], page: Int): F[SearchPage] =
    client.expect[Json](Method.POST(searchRequest(keywords, page), searchUri)).flatMap { json =>
      val c = json.hcursor
      val decoded =
        for
          results <- c.downField("results").as[Option[List[Json]]].map(_.getOrElse(Nil))
          refs <- results.traverse { r =>
            val rc = r.hcursor
            for
              id <- rc.downField("generated_internal_id").as[String]
              modified <- rc.downField("Last Modified Date").as[Option[String]]
            yield UsAwardRef(id, modified.getOrElse(""))
          }
          hasNext <- c.downField("page_metadata").downField("hasNext").as[Option[Boolean]]
        yield SearchPage(refs, hasNext.getOrElse(false))
      decoded match
        case Right(p) => p.pure[F]
        case Left(err) =>
          Temporal[F].raiseError(new Exception(s"Could not decode USAspending search response: ${err.message}"))
    }

  def search(keywords: List[String]): Stream[F, UsAwardRef] =
    val usable = keywords.map(_.trim).filter(_.length >= 3).distinct
    def loop(page: Int): Stream[F, UsAwardRef] =
      if page > maxPages then
        Stream.exec(Logger[F].warn(s"USAspending search exceeded $maxPages pages; the rest is not fetched"))
      else
        Stream.eval(fetchPage(usable, page)).flatMap { p =>
          val valid = Stream.evalSeq(p.refs.filterA { ref =>
            if FileUsAwardArchive.isValidId(ref.awardId) then true.pure[F]
            else Logger[F].warn(s"Ignoring unexpected award id from USAspending search: '${ref.awardId}'").as(false)
          })
          if p.hasNext && p.refs.nonEmpty then valid ++ loop(page + 1) else valid
        }
    if usable.isEmpty then Stream.empty else loop(1)

  // The record is served as application/json; the default text decoder would only accept text/*.
  private given jsonAsText: EntityDecoder[F, String] =
    EntityDecoder.decodeBy(MediaRange.`*/*`)(EntityDecoder.text[F].decode(_, strict = false))

  private val maxFetchRetries = 2
  private val retryBackoff = 2.seconds

  def fetchAward(awardId: String): F[String] =
    if !FileUsAwardArchive.isValidId(awardId) then
      Temporal[F].raiseError(new IllegalArgumentException(s"Not a valid USAspending award id: '$awardId'"))
    else
      def attempt(retriesLeft: Int): F[String] =
        client.expect[String](Request[F](Method.GET, awardUri(awardId))).recoverWith {
          case UnexpectedStatus(status, _, _) if (status.code == 429 || status.code >= 500) && retriesLeft > 0 =>
            Temporal[F].sleep(retryBackoff) *> attempt(retriesLeft - 1)
        }
      attempt(maxFetchRetries)

object UsaSpendingApiClient:
  val defaultBaseUri: Uri = Uri.unsafeFromString("https://api.usaspending.gov")
