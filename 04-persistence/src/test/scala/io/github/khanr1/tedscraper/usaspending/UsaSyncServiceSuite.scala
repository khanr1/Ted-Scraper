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

import io.github.khanr1.tedscraper.repositories.{UsAwardArchive, UsAwardRef, UsaSpendingClient}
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
      broken: Set[String] = Set.empty
  ): UsaSpendingClient[IO] = new UsaSpendingClient[IO]:
    def search(keywords: List[String]): Stream[IO, UsAwardRef] = Stream.emits(refs)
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
      out <- UsaSyncService
        .make[IO](
          stubClient(refs, fetched, served, broken),
          stubArchive(store, unreadable),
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
