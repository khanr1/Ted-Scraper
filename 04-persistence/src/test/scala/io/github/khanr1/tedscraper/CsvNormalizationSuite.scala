package io.github.khanr1.tedscraper

import cats.effect.IO
import cats.syntax.all.*
import fs2.Stream
import weaver.*

import java.io.File

import io.github.khanr1.tedscraper.services.r208.r208Services
import io.github.khanr1.tedscraper.services.r209.r209Services
import io.github.khanr1.tedscraper.services.eforms.EFormsNoticeService
import io.github.khanr1.tedscraper.repositories.r208.{NoticeRepository as R208Repo}
import io.github.khanr1.tedscraper.repositories.r209.{NoticeRepository as R209Repo}
import io.github.khanr1.tedscraper.repositories.eforms.EFormsNoticeRepository

/** Regression coverage for two fixes:
 *   - date columns (publication_date/dispatch_date/award_date) always render as YYYY-MM-DD
 *   - a notice repeated once per language in the source XML produces a single CSV
 *     output (one row set for r208/r209, one deterministic language's text for eForms),
 *     never one per language
 *
 * Exercised against real multilingual notices found in the test-resource corpus, plus one
 * monolingual "control" file per format to confirm ordinary notices are unaffected.
 */
object CsvNormalizationSuite extends SimpleIOSuite:

  private lazy val projectRoot: File =
    var dir = new File(".").getAbsoluteFile
    while dir != null && !new File(dir, "build.sbt").exists() do dir = dir.getParentFile
    dir

  private def resource(path: String): File =
    new File(projectRoot, s"04-persistence/src/test/resources/TED_12-05-2026/$path")

  private val dateFormat = """\d{4}-\d{2}-\d{2}""".r

  // ── Minimal CSV parsing (handles quoted fields containing commas, e.g. CA names) ──

  private def parseCsvLine(line: String): List[String] =
    val fields = scala.collection.mutable.ListBuffer.empty[String]
    val sb     = new StringBuilder
    var inQuotes = false
    var i = 0
    while i < line.length do
      val c = line(i)
      if inQuotes then
        if c == '"' then
          if i + 1 < line.length && line(i + 1) == '"' then { sb.append('"'); i += 1 }
          else inQuotes = false
        else sb.append(c)
      else if c == '"' then inQuotes = true
      else if c == ',' then { fields += sb.toString; sb.clear() }
      else sb.append(c)
      i += 1
    fields += sb.toString
    fields.toList

  private def rowsAsMaps(lines: List[String]): List[Map[String, String]] =
    val header = parseCsvLine(lines.head)
    lines.tail.map(l => header.zip(parseCsvLine(l)).toMap)

  private def datesOk(rows: List[Map[String, String]]): Expectations =
    val dateCols = List("publication_date", "dispatch_date", "award_date")
    rows.foldLeft(expect(true)) { (acc, row) =>
      dateCols.foldLeft(acc) { (acc2, col) =>
        row.get(col).filter(_.nonEmpty) match
          case Some(v) => acc2 and expect(dateFormat.matches(v))
          case None    => acc2
      }
    }

  // ── r208 ─────────────────────────────────────────────────────────────────────

  private val stubR208 = new R208Repo[IO]:
    def getAll: Stream[IO, r208.Notice] = Stream.empty
  private val r208Svc = r208Services.make[IO](stubR208)

  private def r208Rows(fileName: String): IO[List[Map[String, String]]] =
    IO.blocking(r208.parser.XmlParser.parse(resource(s"R2.0.8.S02.E01/$fileName"))).flatMap {
      case Left(e)  => IO.raiseError(new Exception(s"$fileName: ${e.message}"))
      case Right(n) =>
        r208Svc.toCSV(Stream.emit(n)).compile.toList.map(rowsAsMaps)
    }

  private def r208RowsAt(dir: String, fileName: String): IO[List[Map[String, String]]] =
    IO.blocking(r208.parser.XmlParser.parse(resource(s"$dir/$fileName"))).flatMap {
      case Left(e)  => IO.raiseError(new Exception(s"$fileName: ${e.message}"))
      case Right(n) =>
        r208Svc.toCSV(Stream.emit(n)).compile.toList.map(rowsAsMaps)
    }

  test("r208 EN/FR notice (59079-2017.xml) yields one English row, not two") {
    r208Rows("59079-2017.xml").map { rows =>
      expect(rows.size == 1) and
      expect(rows.head("ca_name").contains("Paul-Scherrer-Institut (PSI), Strategischer Einkauf")) and
      expect(rows.head("ca_name").contains("Purchasing Department")) and
      expect(!rows.head("ca_name").contains("Achat")) and
      expect(rows.head("contract_title").contains("Large bore cryo-magnet")) and
      expect(rows.head("award_date") == "2017-02-09") and
      expect(rows.head("winner_name") == "Oxford Instruments GmbH") and
      datesOk(rows)
    }
  }

  test("r208 DE/EN notice (456124-2017.xml) yields one English row, not two") {
    r208RowsAt("R2.0.8.S03.E01", "456124-2017.xml").map { rows =>
      expect(rows.size == 1) and
      expect(rows.head("ca_name") == "Deutsches Elektronen- Synchrotron DESY in der Helmholtz Gemeinschaft") and
      expect(rows.head("contract_title").contains("EO003-17")) and
      expect(rows.head("contract_title").contains("delivery, construction and commissioning")) and
      expect(!rows.head("contract_title").contains("EV013-17")) and
      datesOk(rows)
    }
  }

  test("r208 single-digit month in source XML is zero-padded (220974-2016.xml)") {
    r208Rows("220974-2016.xml").map { rows =>
      expect(rows.size == 1) and
      expect(rows.head("award_date") == "2016-06-23") and
      datesOk(rows)
    }
  }

  test("r208 monolingual control notice (167175-2016.xml) is unaffected") {
    r208Rows("167175-2016.xml").map { rows =>
      expect(rows.size == 1) and datesOk(rows)
    }
  }

  // ── r209 ─────────────────────────────────────────────────────────────────────

  private val stubR209 = new R209Repo[IO]:
    def getAll: Stream[IO, r209.Notice] = Stream.empty
  private val r209Svc = r209Services.make[IO](stubR209)

  private def r209Rows(dir: String, fileName: String): IO[List[Map[String, String]]] =
    IO.blocking(r209.parser.XmlParser.parse(resource(s"$dir/$fileName"))).flatMap {
      case Left(e)  => IO.raiseError(new Exception(s"$fileName: ${e.message}"))
      case Right(n) =>
        r209Svc.toCSV(Stream.emit(n)).compile.toList.map(rowsAsMaps)
    }

  test("r209 EN/FR notice (408672-2017.xml) yields one English row, not two") {
    r209Rows("R2.0.9.S02.E01", "408672-2017.xml").map { rows =>
      expect(rows.size == 1) and
      expect(rows.head("ca_name").contains("Paul-Scherrer-Institut (PSI), Strategischer Einkauf")) and
      expect(!rows.head("ca_name").contains("Achat")) and
      expect(rows.head("contract_title").contains("Cryogen-free dilution refrigerator")) and
      expect(rows.head("winner_name") == "Oxford Instruments GmbH") and
      datesOk(rows)
    }
  }

  test("r209 monolingual control notice (164197-2018.xml) is unaffected") {
    r209Rows("R2.0.9.S02.E01", "164197-2018.xml").map { rows =>
      expect(rows.nonEmpty) and datesOk(rows)
    }
  }

  // ── eForms ───────────────────────────────────────────────────────────────────

  private val stubEForms = new EFormsNoticeRepository[IO]:
    def getAll: Stream[IO, eforms.NoticeForm] = Stream.empty
  private val eformsSvc = EFormsNoticeService.make[IO](stubEForms)

  private def eformsRows(dir: String, fileName: String): IO[List[Map[String, String]]] =
    IO.blocking(eforms.parser.EFormsXmlParser.parse(resource(s"$dir/$fileName"))).flatMap {
      case Left(e)  => IO.raiseError(new Exception(s"$fileName: ${e.message}"))
      case Right(n) =>
        eformsSvc.toCSV(Stream.emit(n)).compile.toList.map(rowsAsMaps)
    }

  test("eForms DEU/ENG notice (80648-2024.xml) renders English text, not German") {
    eformsRows("eforms-sdk-1.7", "80648-2024.xml").map { rows =>
      rows.foldLeft(expect(rows.size == 2)) { (acc, row) =>
        acc and
        expect(row("contract_title") == "Cryostat - PR255027-2480-W") and
        expect(row("short_description") == "Cryostat") and
        expect(!row("contract_title").contains("Kryostate")) and
        expect(!row("short_description").contains("Kryostate"))
      } and datesOk(rows)
    }
  }

  test("eForms parser keeps every language variant (does not pick one at parse time)") {
    IO.blocking(eforms.parser.EFormsXmlParser.parse(resource("eforms-sdk-1.7/80648-2024.xml"))).map {
      case Left(e)  => failure(s"parse failed: ${e.message}")
      case Right(n) =>
        val langs = n.data.procedureScope.map(_.lotTitle.values.map(_._1).toSet).getOrElse(Set.empty)
        expect(langs == Set("DEU", "ENG"))
    }
  }

  test("eForms monolingual control notice (28660-2025.xml) is unaffected") {
    eformsRows("eforms-sdk-1.10", "28660-2025.xml").map { rows =>
      expect(rows.nonEmpty) and datesOk(rows)
    }
  }
