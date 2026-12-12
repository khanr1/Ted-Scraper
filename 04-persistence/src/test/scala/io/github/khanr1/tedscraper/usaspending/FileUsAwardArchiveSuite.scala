package io.github.khanr1.tedscraper
package usaspending

import cats.effect.IO
import fs2.Stream
import fs2.io.file.{Files, Path}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger
import weaver.*

object FileUsAwardArchiveSuite extends SimpleIOSuite:

  private given Logger[IO] = NoOpLogger[IO]

  private val tempDir = Files[IO].tempDirectory
  private val id = "CONT_AWD_P1_1341_-NONE-_-NONE-"

  private def write(p: Path, content: String): IO[Unit] =
    Stream.emit(content).through(Files[IO].writeUtf8(p)).compile.drain

  test("an award that was saved is found again; one that was not is None") {
    tempDir.use { dir =>
      val archive = FileUsAwardArchive[IO](dir)
      for
        before <- archive.get(id)
        saved <- archive.save(id, UsAwardFixtures.minimalJson(id))
        after <- archive.get(id)
        onDisk <- Files[IO].readUtf8(dir / s"$id.json").compile.string
      yield expect(before.isEmpty) and expect(after.contains(saved)) and
        expect(saved.awardId == id) and expect(onDisk == UsAwardFixtures.minimalJson(id))
    }
  }

  test("saving again replaces the record (a contract is modified over time)") {
    tempDir.use { dir =>
      val archive = FileUsAwardArchive[IO](dir)
      for
        _ <- archive.save(id, UsAwardFixtures.minimalJson(id, "2024-06-13"))
        _ <- archive.save(id, UsAwardFixtures.minimalJson(id, "2025-01-20"))
        now <- archive.get(id)
      yield expect(now.map(_.lastModified).contains("2025-01-20"))
    }
  }

  test("a response that is not an award record is refused and does not replace the good file") {
    tempDir.use { dir =>
      val archive = FileUsAwardArchive[IO](dir)
      for
        _ <- archive.save(id, UsAwardFixtures.minimalJson(id))
        bad <- archive.save(id, """{"detail":"Internal error"}""").attempt
        still <- archive.get(id)
      yield expect(bad.isLeft) and expect(still.map(_.awardId).contains(id))
    }
  }

  test("an id that could leave the directory is refused") {
    tempDir.use { dir =>
      val archive = FileUsAwardArchive[IO](dir)
      for
        get <- archive.get("../secret").attempt
        save <- archive.save("CONT_AWD_../x", UsAwardFixtures.minimalJson("x")).attempt
      yield expect(get.isLeft) and expect(save.isLeft)
    }
  }

  test("all lists every readable award, skips the rest, and is empty for a missing directory") {
    tempDir.use { dir =>
      val archive = FileUsAwardArchive[IO](dir)
      for
        _ <- archive.save("CONT_AWD_B_1_-NONE-_-NONE-", UsAwardFixtures.minimalJson("CONT_AWD_B_1_-NONE-_-NONE-"))
        _ <- archive.save("CONT_AWD_A_1_-NONE-_-NONE-", UsAwardFixtures.minimalJson("CONT_AWD_A_1_-NONE-_-NONE-"))
        _ <- write(dir / "CONT_AWD_C_1_-NONE-_-NONE-.json", "not json")
        _ <- write(dir / "notes.txt", "ignored")
        all <- archive.all.compile.toList
        none <- FileUsAwardArchive[IO](dir / "absent").all.compile.toList
      yield expect(all.map(_.awardId) == List("CONT_AWD_A_1_-NONE-_-NONE-", "CONT_AWD_B_1_-NONE-_-NONE-")) and
        expect(none.isEmpty)
    }
  }

  private val grantId = "ASST_NON_2510580_049"
  private val prime = "CONT_AWD_0001_9700_FA870215D0001_9700"

  test("grants and subawards live in folders of their own, which the contract archive does not read") {
    tempDir.use { dir =>
      val contracts = FileUsAwardArchive[IO](dir)
      val grants = FileUsGrantArchive[IO](dir / "grants")
      val subawards = FileUsSubawardArchive[IO](dir / "subawards")
      for
        _ <- contracts.save(id, UsAwardFixtures.minimalJson(id))
        // Neither folder exists yet: saving creates it.
        grant <- grants.save(grantId, s"""{"generated_unique_award_id":"$grantId","fain":"2510580"}""")
        _ <- subawards.save(prime, List(UsAwardFixtures.subawardJson()))
        found <- grants.get(grantId)
        allContracts <- contracts.all.compile.toList
        allGrants <- grants.all.compile.toList
      yield expect(grant.fain == "2510580") and expect(found.contains(grant)) and
        expect(allContracts.map(_.awardId) == List(id)) and expect(allGrants.map(_.awardId) == List(grantId))
    }
  }

  test("the subawards of a prime award are stored together, as served, and replaced together") {
    tempDir.use { dir =>
      val archive = FileUsSubawardArchive[IO](dir)
      val first = UsAwardFixtures.subawardJson(subawardId = "S1", amount = "100000.0")
      val second = UsAwardFixtures.subawardJson(subawardId = "S2", amount = "-2000.0")
      val other = UsAwardFixtures.subawardJson(primeAwardId = "ASST_NON_W911NF_2100", subawardId = "S3")
      for
        // The same row twice is one record.
        saved <- archive.save(prime, List(first, second, first))
        _ <- archive.save("ASST_NON_W911NF_2100", List(other))
        both <- archive.all.compile.toList
        onDisk <- Files[IO].readUtf8(dir / s"$prime.json").compile.string
        _ <- archive.save(prime, List(second))
        after <- archive.all.compile.toList
      yield expect(saved.map(_.subawardId) == List("S1", "S2")) and
        expect(both.map(_.subawardId) == List("S3", "S1", "S2")) and
        expect(onDisk.contains(""""Sub-Recipient Location":{"location_country_code":"USA"""")) and
        expect(after.map(_.subawardId) == List("S3", "S2"))
    }
  }

  test("subaward rows are refused for an unsafe prime id, for another prime, or when they are not rows") {
    tempDir.use { dir =>
      val archive = FileUsSubawardArchive[IO](dir)
      for
        unsafe <- archive.save("../x", List(UsAwardFixtures.subawardJson(primeAwardId = "../x"))).attempt
        mixed <- archive.save(prime, List(UsAwardFixtures.subawardJson(primeAwardId = "CONT_AWD_OTHER_1"))).attempt
        notRows <- archive.save(prime, List("not json")).attempt
        _ <- write(dir / "CONT_AWD_BROKEN_1.json", """{"not":"a list"}""")
        all <- archive.all.compile.toList
        none <- FileUsSubawardArchive[IO](dir / "absent").all.compile.toList
      yield expect(unsafe.isLeft) and expect(mixed.isLeft) and expect(notRows.isLeft) and
        expect(all.isEmpty) and expect(none.isEmpty)
    }
  }

