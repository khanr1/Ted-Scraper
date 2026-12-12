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

  test("first launch also creates the US data directory and the default US keyword file") {
    tempDir.use { base =>
      for
        ws <- Program.ensureWorkspace[IO](base)
        dirExists <- Files[IO].isDirectory(base / "datadir-usa")
        keywords <- read(base / "usa-sync-keywords.txt")
      yield expect(dirExists) and expect(ws.usaDir == base / "datadir-usa") and
        expect(ws.usaKeywordsFile == base / "usa-sync-keywords.txt") and
        expect(ws.usAwards == base / "UsAwards.csv") and expect(ws.usGrants == base / "UsGrants.csv") and
        expect(ws.usaGrantsDir == base / "datadir-usa" / "grants") and
        expect(ws.usaSubawardsDir == base / "datadir-usa" / "subawards") and
        expect(Program.keywordsOf(keywords).contains("dilution refrigerator")) and
        expect(Program.keywordsOf(keywords).forall(k => k.length >= 3 && !k.startsWith("#")))
    }
  }

  test("an existing US archive and edited US keywords are left untouched; an override creates no file") {
    tempDir.use { base =>
      val custom = base / "my-keywords.txt"
      for
        _ <- Files[IO].createDirectories(base / "datadir-usa")
        _ <- write(base / "datadir-usa" / "CONT_AWD_X_1_-NONE-_-NONE-.json", "{}")
        _ <- write(base / "usa-sync-keywords.txt", "my keyword\n")
        _ <- Program.ensureWorkspace[IO](base)
        keywords <- read(base / "usa-sync-keywords.txt")
        kept <- read(base / "datadir-usa" / "CONT_AWD_X_1_-NONE-_-NONE-.json")
        _ <- Files[IO].delete(base / "usa-sync-keywords.txt")
        ws <- Program.ensureWorkspace[IO](base, usaKeywordsOverride = Some(custom))
        created <- Files[IO].exists(base / "usa-sync-keywords.txt")
      yield expect(keywords == "my keyword\n") and expect(kept == "{}") and
        expect(ws.usaKeywordsFile == custom) and expect(!created)
    }
  }

  test("the US awards CSV has only its header for an empty archive, and one row per archived market award") {
    val id = "CONT_AWD_P1_1341_-NONE-_-NONE-"
    val record =
      s"""{"generated_unique_award_id":"$id","piid":"P1","description":"DILUTION REFRIGERATOR",
         | "date_signed":"2024-06-13","total_obligation":729305.06,
         | "recipient":{"recipient_name":"BLUEFORS INC","location":{"location_country_code":"USA"}}}""".stripMargin
    tempDir.use { base =>
      for
        ws <- Program.ensureWorkspace[IO](base)
        _ <- Program.exportCsv[IO](ws)
        empty <- read(ws.usAwards)
        _ <- write(ws.usaDir / s"$id.json", record)
        _ <- Program.exportCsv[IO](ws)
        one <- read(ws.usAwards)
        lines = one.split("\n").toList.filter(_.nonEmpty)
      yield expect(empty.split("\n").toList.filter(_.nonEmpty) == List(lines.head)) and
        expect(lines.head.endsWith(",psc,naics")) and expect(lines.size == 2) and
        expect(lines(1).contains(",dilution,2024,2024-06-13,")) and
        expect(lines(1).contains(",Bluefors,BLUEFORS INC,US,")) and
        // 729305.06 USD at the bundled 2024 rate.
        expect(lines(1).contains(",729305.06,USD,"))
    }
  }

  test("archived subawards are rows of the US awards CSV, and archived grants make the US grants CSV") {
    val prime = "CONT_AWD_0001_9700_FA870215D0001_9700"
    val subawards =
      s"""[{"Sub-Award ID":"7000619031","Sub-Award Type":"sub-contract","Sub-Awardee Name":"BLUEFORS INC",
         | "Sub-Award Date":"2024-06-27","Sub-Award Amount":2232284.76,"Sub-Award Description":"LABORATORY EQUIPMENT",
         | "Awarding Sub Agency":"Department of the Air Force","Prime Recipient Name":"MASSACHUSETTS INSTITUTE OF TECHNOLOGY",
         | "prime_award_generated_internal_id":"$prime"}]""".stripMargin
    val grant =
      """{"generated_unique_award_id":"ASST_NON_2510580_049","fain":"2510580",
        | "description":"MRI: ACQUISITION OF A DILUTION REFRIGERATOR","date_signed":"2024-02-26",
        | "total_obligation":500000,"recipient":{"recipient_name":"ACME UNIVERSITY"},
        | "awarding_agency":{"toptier_agency":{"name":"National Science Foundation"}}}""".stripMargin
    tempDir.use { base =>
      for
        ws <- Program.ensureWorkspace[IO](base)
        _ <- Program.exportCsv[IO](ws)
        noGrants <- read(ws.usGrants)
        _ <- Files[IO].createDirectories(ws.usaSubawardsDir) *> Files[IO].createDirectories(ws.usaGrantsDir)
        _ <- write(ws.usaSubawardsDir / s"$prime.json", subawards)
        _ <- write(ws.usaGrantsDir / "ASST_NON_2510580_049.json", grant)
        _ <- Program.exportCsv[IO](ws)
        awards <- read(ws.usAwards)
        grants <- read(ws.usGrants)
        awardLines = awards.split("\n").toList.filter(_.nonEmpty)
        grantLines = grants.split("\n").toList.filter(_.nonEmpty)
      yield expect(noGrants.split("\n").toList.filter(_.nonEmpty) == List(grantLines.head)) and
        expect(grantLines.head.startsWith("grant_id,category,flags,")) and expect(grantLines.size == 2) and
        expect(grantLines(1).startsWith("2510580,dilution,equipment_grant,2024,2024-02-26,")) and
        expect(grantLines(1).contains(",ACME UNIVERSITY,,National Science Foundation,")) and
        expect(awardLines.size == 2) and
        expect(awardLines(1).startsWith(s"$prime,,cryo_vendor,2024,2024-06-27,,")) and
        expect(awardLines(1).contains(",Bluefors,BLUEFORS INC,,")) and
        expect(awardLines(1).contains(",2232284.76,USD,")) and expect(awardLines(1).contains(",subaward,7000619031,sub-contract,"))
    }
  }

  pureTest("a keyword file: one keyword per line, comments and blank lines skipped") {
    expect(Program.keywordsOf("# what\n dilution refrigerator \n\n#who\nbluefors\n") ==
      List("dilution refrigerator", "bluefors"))
  }
