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

import io.github.khanr1.tedscraper.repositories.{UsAwardRef, UsSubawardRow, UsaSpendingClient}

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
  *   - award types `02`–`05` are the grants and cooperative agreements; their ids start with
  *     `ASST_` and their records come from the same route as a contract's.
  *   - the same search with `"subawards": true` returns subawards instead — one row per report
  *     of a subaward, with its own field names (`UsSubawardJson.fields`) and no detail route.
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
  private val grantTypes = List("02", "03", "04", "05")
  private val pageSize = 100

  // The search is backed by an index that pages to a limited depth; well beyond what the keyword
  // lists used here return. Reaching the cap is reported, not silently truncated.
  private val maxPages = 200

  private def strings(values: List[String]): Json = Json.fromValues(values.map(Json.fromString))

  private def usable(keywords: List[String]): List[String] =
    keywords.map(_.trim).filter(_.length >= 3).distinct

  private case class Page[A](items: List[A], hasNext: Boolean)

  private def fetchPage[A](body: Json)(decodeResult: Json => Either[String, A]): F[Page[A]] =
    client.expect[Json](Method.POST(body, searchUri)).flatMap { json =>
      val c = json.hcursor
      val decoded =
        for
          results <- c.downField("results").as[Option[List[Json]]].left.map(_.message).map(_.getOrElse(Nil))
          items <- results.traverse(decodeResult)
          hasNext <- c.downField("page_metadata").downField("hasNext").as[Option[Boolean]].left.map(_.message)
        yield Page(items, hasNext.getOrElse(false))
      decoded match
        case Right(p) => p.pure[F]
        case Left(reason) =>
          Temporal[F].raiseError(new Exception(s"Could not decode USAspending search response: $reason"))
    }

  // ── Contracts and grants ────────────────────────────────────────────────────

  private def awardRequest(keywords: List[String], types: List[String], page: Int): Json =
    Json.obj(
      "filters" -> Json.obj("keywords" -> strings(keywords), "award_type_codes" -> strings(types)),
      "fields" -> strings(List("Award ID", "Last Modified Date")),
      "limit" -> Json.fromInt(pageSize),
      "page" -> Json.fromInt(page),
      // A fixed order, so that pages do not overlap.
      "sort" -> Json.fromString("Award ID"),
      "order" -> Json.fromString("asc")
    )

  private def awardRef(result: Json): Either[String, UsAwardRef] =
    val rc = result.hcursor
    (for
      id <- rc.downField("generated_internal_id").as[String]
      modified <- rc.downField("Last Modified Date").as[Option[String]]
    yield UsAwardRef(id, modified.getOrElse(""))).left.map(_.message)

  private def searchAwards(keywords: List[String], types: List[String]): Stream[F, UsAwardRef] =
    val words = usable(keywords)
    def loop(page: Int): Stream[F, UsAwardRef] =
      if page > maxPages then
        Stream.exec(Logger[F].warn(s"USAspending search exceeded $maxPages pages; the rest is not fetched"))
      else
        Stream.eval(fetchPage(awardRequest(words, types, page))(awardRef)).flatMap { p =>
          val valid = Stream.evalSeq(p.items.filterA { ref =>
            if FileUsAwardArchive.isValidId(ref.awardId) then true.pure[F]
            else Logger[F].warn(s"Ignoring unexpected award id from USAspending search: '${ref.awardId}'").as(false)
          })
          if p.hasNext && p.items.nonEmpty then valid ++ loop(page + 1) else valid
        }
    if words.isEmpty then Stream.empty else loop(1)

  def search(keywords: List[String]): Stream[F, UsAwardRef] = searchAwards(keywords, contractTypes)

  def searchGrants(keywords: List[String]): Stream[F, UsAwardRef] = searchAwards(keywords, grantTypes)

  // ── Subawards ───────────────────────────────────────────────────────────────

  private def subawardRequest(keywords: List[String], types: List[String], limit: Int, page: Int): Json =
    Json.obj(
      "subawards" -> Json.True,
      "filters" -> Json.obj("keywords" -> strings(keywords), "award_type_codes" -> strings(types)),
      "fields" -> strings(UsSubawardJson.fields),
      "limit" -> Json.fromInt(limit),
      "page" -> Json.fromInt(page),
      "sort" -> Json.fromString("Sub-Award ID"),
      "order" -> Json.fromString("asc")
    )

  private def subawardRow(result: Json): Either[String, UsSubawardRow] =
    UsSubawardJson.decode(result).map(sub => UsSubawardRow(sub.primeAwardId, result.noSpaces))

  // A run of single rows that all fail is the service, not the rows.
  private val maxRowFailures = 5

  /** The subawards under awards of `types` (one group per request: the API refuses contract and
    * grant types together). The API cuts a response off beyond a few hundred kilobytes, and some
    * subaward descriptions are whole documents (66,000 characters each): a page of 100 that
    * holds a dozen of them never arrives whole. Such a page is fetched again row by row.
    */
  private def searchSubawardsOf(keywords: List[String], types: List[String]): Stream[F, UsSubawardRow] =
    def valid(rows: List[UsSubawardRow]): Stream[F, UsSubawardRow] =
      Stream.evalSeq(rows.filterA { row =>
        if FileUsAwardArchive.isValidId(row.primeAwardId) then true.pure[F]
        else Logger[F].warn(s"Ignoring a subaward of unexpected prime award '${row.primeAwardId}'").as(false)
      })

    // Rows `first` to `last`, one request each, then Left(the search has more after `last`).
    def rowByRow(first: Int, last: Int): Stream[F, Either[Boolean, UsSubawardRow]] =
      def go(row: Int, failures: Int): Stream[F, Either[Boolean, UsSubawardRow]] =
        if row > last then Stream.emit(Left(true))
        else
          Stream.eval(fetchPage(subawardRequest(keywords, types, 1, row))(subawardRow).attempt).flatMap {
            case Right(p) if p.items.isEmpty => Stream.emit(Left(false))
            case Right(p) =>
              Stream.emits(p.items.map(Right(_))) ++
                (if p.hasNext then go(row + 1, 0) else Stream.emit(Left(false)))
            case Left(err) if failures + 1 >= maxRowFailures => Stream.raiseError[F](err)
            case Left(err) =>
              Stream.exec(Logger[F].warn(err)(s"Subaward search row $row not readable; skipped")) ++
                go(row + 1, failures + 1)
          }
      go(first, 0)

    def loop(page: Int): Stream[F, UsSubawardRow] =
      if page > maxPages then
        Stream.exec(Logger[F].warn(s"USAspending search exceeded $maxPages pages; the rest is not fetched"))
      else
        Stream.eval(fetchPage(subawardRequest(keywords, types, pageSize, page))(subawardRow).attempt).flatMap {
          case Right(p) =>
            if p.hasNext && p.items.nonEmpty then valid(p.items) ++ loop(page + 1) else valid(p.items)
          case Left(_) =>
            Stream.exec(Logger[F].info(s"Subaward search page $page did not arrive whole; reading it row by row")) ++
              rowByRow((page - 1) * pageSize + 1, page * pageSize).flatMap {
                case Right(row)  => valid(List(row))
                case Left(true)  => loop(page + 1)
                case Left(false) => Stream.empty
              }
        }
    loop(1)

  def searchSubawards(keywords: List[String]): Stream[F, UsSubawardRow] =
    val words = usable(keywords)
    if words.isEmpty then Stream.empty
    else searchSubawardsOf(words, contractTypes) ++ searchSubawardsOf(words, grantTypes)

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
