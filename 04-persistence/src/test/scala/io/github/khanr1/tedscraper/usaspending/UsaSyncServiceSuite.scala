package io.github.khanr1.tedscraper
package usaspending

import cats.effect.IO
import cats.effect.kernel.Ref
import cats.syntax.all.*
import fs2.Stream
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger
import weaver.*

import scala.concurrent.duration.Duration

import io.github.khanr1.tedscraper.repositories.{
  UsAwardArchive,
  UsAwardRef,
  UsGrantArchive,
  UsSubawardArchive,
  UsSubawardRow,
  UsaSpendingClient
}
import io.github.khanr1.tedscraper.services.UsaSyncService

// UsaSyncService against stub client and archive: no network, no files.
object UsaSyncServiceSuite extends SimpleIOSuite:

  private given Logger[IO] = NoOpLogger[IO]

  /** Serves `refs` for any keywords. The "record" of an award is just its modification date,
    * `served(id)`; ids in `broken` fail. Every fetched id is recorded.
    */
  private def stubClient(
      refs: List[UsAwardRef],
      fetched: Ref[IO, List[String]],
      served: String => String = _ => "2024-06-13",
      broken: Set[String] = Set.empty,
      grantRefs: List[UsAwardRef] = Nil,
      subawardRows: Stream[IO, UsSubawardRow] = Stream.empty
  ): UsaSpendingClient[IO] = new UsaSpendingClient[IO]:
    def search(keywords: List[String]): Stream[IO, UsAwardRef] = Stream.emits(refs)
    def searchGrants(keywords: List[String]): Stream[IO, UsAwardRef] = Stream.emits(grantRefs)
    def searchSubawards(keywords: List[String]): Stream[IO, UsSubawardRow] = subawardRows
    def fetchAward(awardId: String): IO[String] =
      fetched.update(_ :+ awardId) *>
        (if broken(awardId) then IO.raiseError(new Exception(s"boom $awardId")) else IO.pure(served(awardId)))

  /** In memory; `unreadable` ids fail on `get`, like a damaged file. */
  private def stubArchive(
      store: Ref[IO, Map[String, UsAward]],
      unreadable: Set[String] = Set.empty
  ): UsAwardArchive[IO] = new UsAwardArchive[IO]:
    def get(awardId: String): IO[Option[UsAward]] =
      if unreadable(awardId) then IO.raiseError(new Exception("damaged")) else store.get.map(_.get(awardId))
    def save(awardId: String, rawJson: String): IO[UsAward] =
      val award = UsAwardFixtures.award(awardId = awardId, lastModified = rawJson)
      store.update(_.updated(awardId, award)).as(award)
    def all: Stream[IO, UsAward] = Stream.eval(store.get).flatMap(m => Stream.emits(m.values.toList))

  /** In memory, like `stubArchive`: the "record" of a grant is its modification date. */
  private def stubGrantArchive(store: Ref[IO, Map[String, UsGrant]]): UsGrantArchive[IO] = new UsGrantArchive[IO]:
    def get(awardId: String): IO[Option[UsGrant]] = store.get.map(_.get(awardId))
    def save(awardId: String, rawJson: String): IO[UsGrant] =
      val grant = UsAwardFixtures.grant(awardId = awardId, lastModified = rawJson)
      store.update(_.updated(awardId, grant)).as(grant)
    def all: Stream[IO, UsGrant] = Stream.eval(store.get).flatMap(m => Stream.emits(m.values.toList))

  /** In memory: prime award -> the rows saved for it. A prime in `refused` cannot be saved. */
  private def stubSubawardArchive(
      store: Ref[IO, Map[String, List[String]]],
      refused: Set[String] = Set.empty
  ): UsSubawardArchive[IO] = new UsSubawardArchive[IO]:
    def save(primeAwardId: String, rawRows: List[String]): IO[List[UsSubaward]] =
      if refused(primeAwardId) then IO.raiseError(new Exception("refused"))
      else
        store
          .update(_.updated(primeAwardId, rawRows))
          .as(rawRows.map(raw => UsAwardFixtures.subaward(primeAwardId = primeAwardId, subawardId = raw)))
    def all: Stream[IO, UsSubaward] = Stream.empty

  private def run(
      refs: List[UsAwardRef],
      archived: Map[String, UsAward] = Map.empty,
      served: String => String = _ => "2024-06-13",
      broken: Set[String] = Set.empty,
      unreadable: Set[String] = Set.empty,
      maxConsecutiveFailures: Int = 20
  ): IO[(List[UsAward], List[String], Map[String, UsAward])] =
    for
      fetched <- Ref.of[IO, List[String]](Nil)
      store <- Ref.of[IO, Map[String, UsAward]](archived)
      grantStore <- Ref.of[IO, Map[String, UsGrant]](Map.empty)
      subawardStore <- Ref.of[IO, Map[String, List[String]]](Map.empty)
      out <- UsaSyncService
        .make[IO](
          stubClient(refs, fetched, served, broken),
          stubArchive(store, unreadable),
          stubGrantArchive(grantStore),
          stubSubawardArchive(subawardStore),
          fetchDelay = Duration.Zero,
          maxConsecutiveFailures = maxConsecutiveFailures
        )
        .awards(List("cryostat"))
        .compile
        .toList
      f <- fetched.get
      s <- store.get
    yield (out, f, s)

  test("an award that is not archived is fetched and archived") {
    run(List(UsAwardRef("A", "2024-06-13 10:00:00"))).map { (out, fetched, store) =>
      expect(out.map(_.awardId) == List("A")) and expect(fetched == List("A")) and expect(store.contains("A"))
    }
  }

  test("an archived award with no later modification is not fetched again") {
    val archived = Map("A" -> UsAwardFixtures.award(awardId = "A", lastModified = "2024-06-13"))
    run(
      List(UsAwardRef("A", "2024-06-13 23:59:59"), UsAwardRef("B", "")),
      archived + ("B" -> UsAwardFixtures.award(awardId = "B", lastModified = "2020-01-01"))
    ).map { (out, fetched, _) =>
      expect(out.map(_.awardId) == List("A", "B")) and expect(fetched.isEmpty)
    }
  }

  test("an archived award modified since is fetched again and replaced") {
    val archived = Map("A" -> UsAwardFixtures.award(awardId = "A", lastModified = "2024-06-13"))
    run(List(UsAwardRef("A", "2025-01-20 08:00:00")), archived, served = _ => "2025-01-20").map {
      (out, fetched, store) =>
        expect(fetched == List("A")) and expect(out.map(_.lastModified) == List("2025-01-20")) and
          expect(store("A").lastModified == "2025-01-20")
    }
  }

  test("an archived award that can no longer be read is fetched again") {
    run(List(UsAwardRef("A", "2024-06-13")), unreadable = Set("A")).map { (out, fetched, _) =>
      expect(out.map(_.awardId) == List("A")) and expect(fetched == List("A"))
    }
  }

  test("one failing award is dropped and the others still come through") {
    run(List(UsAwardRef("A", ""), UsAwardRef("B", ""), UsAwardRef("C", "")), broken = Set("B")).map {
      (out, fetched, _) =>
        expect(out.map(_.awardId) == List("A", "C")) and expect(fetched == List("A", "B", "C"))
    }
  }

  test("the sync stops after too many failures in a row") {
    val refs = List("A", "B", "C", "D", "E").map(UsAwardRef(_, ""))
    run(refs, broken = Set("B", "C", "D"), maxConsecutiveFailures = 2).map { (out, fetched, _) =>
      expect(out.map(_.awardId) == List("A")) and expect(fetched == List("A", "B", "C"))
    }
  }

  test("grants are synced like contracts, into their own archive") {
    val archived = Map("G1" -> UsAwardFixtures.grant(awardId = "G1", lastModified = "2024-06-13"))
    val refs = List(UsAwardRef("G1", "2024-06-13 10:00:00"), UsAwardRef("G2", "2025-02-01"), UsAwardRef("G3", ""))
    for
      fetched <- Ref.of[IO, List[String]](Nil)
      contracts <- Ref.of[IO, Map[String, UsAward]](Map.empty)
      grants <- Ref.of[IO, Map[String, UsGrant]](archived)
      subawards <- Ref.of[IO, Map[String, List[String]]](Map.empty)
      out <- UsaSyncService
        .make[IO](
          stubClient(Nil, fetched, broken = Set("G3"), grantRefs = refs),
          stubArchive(contracts),
          stubGrantArchive(grants),
          stubSubawardArchive(subawards),
          fetchDelay = Duration.Zero
        )
        .grants(List("cryostat"))
        .compile
        .toList
      f <- fetched.get
      g <- grants.get
      c <- contracts.get
    yield expect(out.map(_.awardId) == List("G1", "G2")) and expect(f == List("G2", "G3")) and
      expect(g.keySet == Set("G1", "G2")) and expect(c.isEmpty)
  }

  private def syncSubawards(
      rows: Stream[IO, UsSubawardRow],
      archived: Map[String, List[String]] = Map.empty,
      refused: Set[String] = Set.empty
  ): IO[(Either[Throwable, List[UsSubaward]], Map[String, List[String]])] =
    for
      fetched <- Ref.of[IO, List[String]](Nil)
      contracts <- Ref.of[IO, Map[String, UsAward]](Map.empty)
      grants <- Ref.of[IO, Map[String, UsGrant]](Map.empty)
      subawards <- Ref.of[IO, Map[String, List[String]]](archived)
      out <- UsaSyncService
        .make[IO](
          stubClient(Nil, fetched, subawardRows = rows),
          stubArchive(contracts),
          stubGrantArchive(grants),
          stubSubawardArchive(subawards, refused),
          fetchDelay = Duration.Zero
        )
        .subawards(List("bluefors"))
        .attempt
      s <- subawards.get
    yield (out, s)

  test("subawards are archived by prime award, replacing what was stored for that prime only") {
    val rows = Stream.emits(List(UsSubawardRow("P1", "a"), UsSubawardRow("P2", "b"), UsSubawardRow("P1", "c")))
    syncSubawards(rows, archived = Map("P1" -> List("old"), "P9" -> List("kept"))).map { (out, store) =>
      expect(out.map(_.map(s => s.primeAwardId -> s.subawardId)) == Right(List("P1" -> "a", "P1" -> "c", "P2" -> "b"))) and
        expect(store == Map("P1" -> List("a", "c"), "P2" -> List("b"), "P9" -> List("kept")))
    }
  }

  test("a subaward search that fails half-way replaces nothing") {
    val rows = Stream.emit(UsSubawardRow("P1", "a")) ++ Stream.raiseError[IO](new Exception("cut off"))
    syncSubawards(rows, archived = Map("P1" -> List("old", "older"))).map { (out, store) =>
      expect(out.isLeft) and expect(store == Map("P1" -> List("old", "older")))
    }
  }

  test("a prime award whose subawards cannot be stored does not stop the others") {
    val rows = Stream.emits(List(UsSubawardRow("P1", "a"), UsSubawardRow("P2", "b")))
    syncSubawards(rows, refused = Set("P1")).map { (out, store) =>
      expect(out.map(_.map(_.primeAwardId)) == Right(List("P2"))) and expect(store == Map("P2" -> List("b")))
    }
  }
