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
