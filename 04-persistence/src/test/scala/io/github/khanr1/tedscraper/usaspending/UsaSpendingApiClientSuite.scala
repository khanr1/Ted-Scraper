package io.github.khanr1.tedscraper
package usaspending

import cats.effect.IO
import cats.effect.kernel.Ref
import io.circe.Json
import org.http4s.{HttpApp, MediaType, Method, Response, Status}
import org.http4s.circe.*
import org.http4s.client.Client
import org.http4s.headers.{Accept, `Content-Type`}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger
import weaver.*

import io.github.khanr1.tedscraper.repositories.UsAwardRef

/** `UsaSpendingApiClient` against an in-memory app that behaves like the two routes it uses. */
object UsaSpendingApiClientSuite extends SimpleIOSuite:

  private given Logger[IO] = NoOpLogger[IO]

  private def result(id: String, modified: Option[String]): Json =
    Json.obj(
      "internal_id" -> Json.fromInt(1),
      "Award ID" -> Json.fromString(id),
      "Last Modified Date" -> modified.fold(Json.Null)(Json.fromString),
      "generated_internal_id" -> Json.fromString(id)
    )

  private def page(results: List[Json], hasNext: Boolean): Json =
    Json.obj(
      "results" -> Json.fromValues(results),
      "page_metadata" -> Json.obj("hasNext" -> Json.fromBoolean(hasNext))
    )

  /** Serves `pages` in order and records every search request body. */
  private def searchApp(pages: List[Json], seen: Ref[IO, List[Json]]): HttpApp[IO] = HttpApp[IO] { req =>
    if req.method == Method.POST && req.uri.path.renderString == "/api/v2/search/spending_by_award/" then
      for
        body <- req.as[Json]
        _ <- seen.update(_ :+ body)
        n = body.hcursor.downField("page").as[Int].getOrElse(0)
      yield pages.lift(n - 1).fold(Response[IO](Status.BadRequest))(Response[IO](Status.Ok).withEntity(_))
    else IO.pure(Response[IO](Status.NotFound))
  }

  test("search follows the pages until hasNext is false and asks for contracts only") {
    val pages = List(
      page(
        List(
          result("CONT_AWD_A_1341_-NONE-_-NONE-", Some("2024-07-16 14:03:10")),
          result("CONT_AWD_B_9700_-NONE-_-NONE-", None)
        ),
        hasNext = true
      ),
      page(List(result("CONT_AWD_C_8000_-NONE-_-NONE-", Some("2026-09-18 16:58:17"))), hasNext = false)
    )
    for
      seen <- Ref.of[IO, List[Json]](Nil)
      refs <- UsaSpendingApiClient[IO](Client.fromHttpApp(searchApp(pages, seen)))
        .search(List("dilution refrigerator", " bluefors ", "he"))
        .compile
        .toList
      bodies <- seen.get
      filters = bodies.head.hcursor.downField("filters")
    yield expect(
      refs == List(
        UsAwardRef("CONT_AWD_A_1341_-NONE-_-NONE-", "2024-07-16 14:03:10"),
        UsAwardRef("CONT_AWD_B_9700_-NONE-_-NONE-", ""),
        UsAwardRef("CONT_AWD_C_8000_-NONE-_-NONE-", "2026-09-18 16:58:17")
      )
    ) and expect(bodies.size == 2) and
      // Trimmed, and the keyword shorter than three characters is left out.
      expect(filters.downField("keywords").as[List[String]] == Right(List("dilution refrigerator", "bluefors"))) and
      expect(filters.downField("award_type_codes").as[List[String]] == Right(List("A", "B", "C", "D")))
  }

  test("an award id that is not of the expected shape is ignored") {
    val pages = List(
      page(
        List(result("CONT_AWD_A_1341_-NONE-_-NONE-", None), result("../../etc/passwd", None)),
        hasNext = false
      )
    )
    for
      seen <- Ref.of[IO, List[Json]](Nil)
      refs <- UsaSpendingApiClient[IO](Client.fromHttpApp(searchApp(pages, seen)))
        .search(List("cryostat"))
        .compile
        .toList
    yield expect(refs.map(_.awardId) == List("CONT_AWD_A_1341_-NONE-_-NONE-"))
  }

  test("with no usable keyword nothing is requested") {
    for
      seen <- Ref.of[IO, List[Json]](Nil)
      refs <- UsaSpendingApiClient[IO](Client.fromHttpApp(searchApp(Nil, seen)))
        .search(List("", "ab"))
        .compile
        .toList
      bodies <- seen.get
    yield expect(refs.isEmpty) and expect(bodies.isEmpty)
  }

  private val record = UsAwardFixtures.minimalJson("CONT_AWD_A_1341_-NONE-_-NONE-")

  /** The award route: JSON only, refused with 406 for a request that does not accept it; the
    * first `failures` requests are answered with `failWith`.
    */
  private def awardApp(calls: Ref[IO, Int], failures: Int = 0, failWith: Status = Status.TooManyRequests): HttpApp[IO] =
    HttpApp[IO] { req =>
      val acceptsJson =
        req.headers.get[Accept].forall(_.values.exists(_.mediaRange.satisfiedBy(MediaType.application.json)))
      calls.updateAndGet(_ + 1).map { n =>
        if req.uri.path.renderString != "/api/v2/awards/CONT_AWD_A_1341_-NONE-_-NONE-/" then
          Response[IO](Status.NotFound)
        else if n <= failures then Response[IO](failWith)
        else if !acceptsJson then Response[IO](Status.NotAcceptable)
        else
          Response[IO](Status.Ok).withEntity(record).putHeaders(`Content-Type`(MediaType.application.json))
      }
    }

  test("fetchAward returns the record as served") {
    for
      calls <- Ref.of[IO, Int](0)
      raw <- UsaSpendingApiClient[IO](Client.fromHttpApp(awardApp(calls)))
        .fetchAward("CONT_AWD_A_1341_-NONE-_-NONE-")
    yield expect(raw == record)
  }

  test("fetchAward tries again after a 429") {
    for
      calls <- Ref.of[IO, Int](0)
      raw <- UsaSpendingApiClient[IO](Client.fromHttpApp(awardApp(calls, failures = 1)))
        .fetchAward("CONT_AWD_A_1341_-NONE-_-NONE-")
      n <- calls.get
    yield expect(raw == record) and expect(n == 2)
  }

  test("fetchAward does not request an id that is not of the expected shape") {
    for
      calls <- Ref.of[IO, Int](0)
      result <- UsaSpendingApiClient[IO](Client.fromHttpApp(awardApp(calls))).fetchAward("../x").attempt
      n <- calls.get
    yield expect(result.isLeft) and expect(n == 0)
  }
