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

  test("searchGrants asks for grants and cooperative agreements") {
    val pages = List(page(List(result("ASST_NON_2510580_049", Some("2026-03-04 23:56:01"))), hasNext = false))
    for
      seen <- Ref.of[IO, List[Json]](Nil)
      refs <- UsaSpendingApiClient[IO](Client.fromHttpApp(searchApp(pages, seen)))
        .searchGrants(List("dilution refrigerator"))
        .compile
        .toList
      bodies <- seen.get
      types = bodies.map(_.hcursor.downField("filters").downField("award_type_codes").as[List[String]])
    yield expect(refs == List(UsAwardRef("ASST_NON_2510580_049", "2026-03-04 23:56:01"))) and
      expect(types == List(Right(List("02", "03", "04", "05")))) and
      expect(bodies.forall(_.hcursor.downField("subawards").focus.isEmpty))
  }

  private def subRow(primeAwardId: String, subawardId: String): Json =
    io.circe.parser.parse(UsAwardFixtures.subawardJson(primeAwardId = primeAwardId, subawardId = subawardId)).toOption.get

  private val contractPrime = "CONT_AWD_0001_9700_FA870215D0001_9700"
  private val grantPrime = "ASST_NON_W911NF2310077_2100"

  /** The search route for subawards: `rows(first type code)` are all the rows of that group,
    * served `limit` to a page. A page of more than one row holding a row in `tooBig` is cut off
    * (not JSON), as the real API does with very long descriptions.
    */
  private def subawardApp(
      rows: Map[String, List[Json]],
      seen: Ref[IO, List[Json]],
      tooBig: Set[String] = Set.empty
  ): HttpApp[IO] = HttpApp[IO] { req =>
    for
      body <- req.as[Json]
      _ <- seen.update(_ :+ body)
      c = body.hcursor
      group = c.downField("filters").downField("award_type_codes").downArray.as[String].getOrElse("")
      limit = c.downField("limit").as[Int].getOrElse(0)
      n = c.downField("page").as[Int].getOrElse(0)
      all = rows.getOrElse(group, Nil)
      items = all.slice((n - 1) * limit, n * limit)
      cut = limit > 1 && items.exists(_.hcursor.downField("Sub-Award ID").as[String].exists(tooBig))
    yield
      if cut then Response[IO](Status.Ok).withEntity("""{"results":[{"Sub-Award Descr""")
      else Response[IO](Status.Ok).withEntity(page(items, hasNext = n * limit < all.size))
  }

  test("searchSubawards asks for the subawards under contracts, then under grants, page by page") {
    val underContracts = (1 to 101).toList.map(i => subRow(contractPrime, s"C$i"))
    val underGrants = List(subRow(grantPrime, "G1"))
    for
      seen <- Ref.of[IO, List[Json]](Nil)
      rows <- UsaSpendingApiClient[IO](
        Client.fromHttpApp(subawardApp(Map("A" -> underContracts, "02" -> underGrants), seen))
      ).searchSubawards(List("bluefors", "he")).compile.toList
      bodies <- seen.get
      asked = bodies.map { b =>
        val c = b.hcursor
        (
          c.downField("subawards").as[Boolean].getOrElse(false),
          c.downField("filters").downField("award_type_codes").as[List[String]].getOrElse(Nil).mkString,
          c.downField("page").as[Int].getOrElse(0),
          c.downField("filters").downField("keywords").as[List[String]].getOrElse(Nil)
        )
      }
    yield expect(rows.size == 102) and expect(rows.take(101).forall(_.primeAwardId == contractPrime)) and
      expect(rows.last.primeAwardId == grantPrime) and
      // The row is kept as served.
      expect(io.circe.parser.parse(rows.last.rawJson).toOption.contains(underGrants.head)) and
      expect(
        asked == List(
          (true, "ABCD", 1, List("bluefors")),
          (true, "ABCD", 2, List("bluefors")),
          (true, "02030405", 1, List("bluefors"))
        )
      ) and
      expect(bodies.head.hcursor.downField("fields").as[List[String]].exists(_.contains("Sub-Award Description")))
  }

  test("a page that is cut off is read again row by row, and the search goes on after it") {
    val underContracts = (1 to 205).toList.map(i => subRow(contractPrime, s"C$i"))
    for
      seen <- Ref.of[IO, List[Json]](Nil)
      rows <- UsaSpendingApiClient[IO](
        Client.fromHttpApp(subawardApp(Map("A" -> underContracts), seen, tooBig = Set("C150")))
      ).searchSubawards(List("cryostat")).compile.toList
      bodies <- seen.get
      limits = bodies.map(_.hcursor.downField("limit").as[Int].getOrElse(0))
      ids = rows.flatMap(r => UsSubawardJson.decode(r.rawJson).toOption.map(_.subawardId))
    yield expect(ids == (1 to 205).toList.map(i => s"C$i")) and
      // Page 1, page 2 (cut off), its 100 rows one by one, page 3, then the grants' page.
      expect(limits == List(100, 100) ++ List.fill(100)(1) ++ List(100, 100))
  }

  test("a cut-off last page ends where its rows end") {
    val underContracts = (1 to 3).toList.map(i => subRow(contractPrime, s"C$i"))
    for
      seen <- Ref.of[IO, List[Json]](Nil)
      rows <- UsaSpendingApiClient[IO](
        Client.fromHttpApp(subawardApp(Map("A" -> underContracts), seen, tooBig = Set("C2")))
      ).searchSubawards(List("cryostat")).compile.toList
      bodies <- seen.get
    yield expect(rows.size == 3) and
      // One page cut off, three rows one by one, then the grants' page.
      expect(bodies.map(_.hcursor.downField("limit").as[Int].getOrElse(0)) == List(100, 1, 1, 1, 100))
  }

  test("a subaward under a prime award of unexpected id is ignored; a search that only fails is an error") {
    val rows = List(subRow("../x", "S1"), subRow(contractPrime, "S2"))
    val down = HttpApp[IO](_ => IO.pure(Response[IO](Status.ServiceUnavailable)))
    for
      seen <- Ref.of[IO, List[Json]](Nil)
      found <- UsaSpendingApiClient[IO](Client.fromHttpApp(subawardApp(Map("A" -> rows), seen)))
        .searchSubawards(List("cryostat"))
        .compile
        .toList
      failed <- UsaSpendingApiClient[IO](Client.fromHttpApp(down)).searchSubawards(List("cryostat")).compile.toList.attempt
    yield expect(found.map(_.primeAwardId) == List(contractPrime)) and expect(failed.isLeft)
  }

  test("fetchAward also fetches a grant") {
    val grantRecord = """{"generated_unique_award_id":"ASST_NON_2510580_049"}"""
    val app = HttpApp[IO] { req =>
      IO.pure(
        if req.uri.path.renderString == "/api/v2/awards/ASST_NON_2510580_049/" then
          Response[IO](Status.Ok).withEntity(grantRecord).putHeaders(`Content-Type`(MediaType.application.json))
        else Response[IO](Status.NotFound)
      )
    }
    UsaSpendingApiClient[IO](Client.fromHttpApp(app)).fetchAward("ASST_NON_2510580_049").map(raw => expect(raw == grantRecord))
  }

