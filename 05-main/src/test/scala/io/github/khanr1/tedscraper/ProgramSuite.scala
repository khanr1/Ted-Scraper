package io.github.khanr1.tedscraper

import cats.effect.IO
import fs2.Stream
import fs2.io.file.{Files, Path}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger
import weaver.*

/** Launch behaviour: the workspace (data directory, query file, vendor names)
  * is created in the launch folder when missing and never overwritten when present. Runs in
  * temporary folders and never touches the network — `syncFromTed` is not
  * exercised here (see TedSyncServiceSuite / TedApiClientSuite for the sync).
  */
object ProgramSuite extends SimpleIOSuite:

  private given Logger[IO] = NoOpLogger[IO]

  private def read(p: Path): IO[String] = Files[IO].readUtf8(p).compile.string

  private def write(p: Path, content: String): IO[Unit] =
    Stream.emit(content).through(Files[IO].writeUtf8(p)).compile.drain

  private val tempDir = Files[IO].tempDirectory

  test("first launch: creates datadir, the default query file and the default vendor names") {
    tempDir.use { base =>
      for
        ws <- Program.ensureWorkspace[IO](base)
        dirExists <- Files[IO].isDirectory(base / "datadir")
        query <- read(base / "ted-sync-query.txt")
        aliases <- read(base / "vendor-aliases.csv")
      yield expect(dirExists) and
        expect(ws.aliasFile == base / "vendor-aliases.csv") and
        expect(ws.awards == base / "TedAwards.csv") and
        expect(aliases.contains("vendor,winner_contains")) and
        expect(aliases.contains("Bluefors,bluefors")) and
        expect(ws.dataDir == base / "datadir") and
        expect(ws.queryFile == base / "ted-sync-query.txt") and
        expect(ws.output == base / "TedNotice.csv") and
        expect(query.trim.nonEmpty) and
        expect(query.contains("FT~"))
    }
  }

  test("later launches: an existing datadir, an edited query and edited vendor names are left untouched") {
    tempDir.use { base =>
      for
        _ <- Files[IO].createDirectories(base / "datadir")
        _ <- write(base / "datadir" / "1-2020.xml", "<kept/>")
        _ <- write(base / "ted-sync-query.txt", "my own query")
        _ <- write(base / "vendor-aliases.csv", "vendor,winner_contains\nMine,mine\n")
        _ <- Program.ensureWorkspace[IO](base)
        query <- read(base / "ted-sync-query.txt")
        aliases <- read(base / "vendor-aliases.csv")
        kept <- read(base / "datadir" / "1-2020.xml")
      yield expect(query == "my own query") and
        expect(aliases == "vendor,winner_contains\nMine,mine\n") and
        expect(kept == "<kept/>")
    }
  }

  test("a query-file override is used as is and no query file is created in the launch folder") {
    tempDir.use { base =>
      val custom = base / "elsewhere.txt"
      for
        ws <- Program.ensureWorkspace[IO](base, Some(custom))
        created <- Files[IO].exists(base / "ted-sync-query.txt")
        customCreated <- Files[IO].exists(custom)
      yield expect(ws.queryFile == custom) and expect(!created) and expect(!customCreated)
    }
  }

  test("an empty datadir exports the notice CSV and the awards CSV with only their headers") {
    tempDir.use { base =>
      for
        ws <- Program.ensureWorkspace[IO](base)
        _ <- Program.exportCsv[IO](ws)
        csv <- read(ws.output)
        awards <- read(ws.awards)
        lines = csv.split("\n").toList.filter(_.nonEmpty)
        awardLines = awards.split("\n").toList.filter(_.nonEmpty)
      yield expect(lines.size == 1) and expect(lines.head.startsWith("schema_version,")) and
        expect(awardLines.size == 1) and expect(awardLines.head.startsWith("procedure_id,"))
    }
  }

  test("the awards CSV is still written when the vendor names file has been deleted") {
    tempDir.use { base =>
      for
        ws <- Program.ensureWorkspace[IO](base)
        _ <- Files[IO].delete(ws.aliasFile)
        _ <- Program.exportCsv[IO](ws)
        awards <- read(ws.awards)
      yield expect(awards.startsWith("procedure_id,"))
    }
  }
