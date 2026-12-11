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

  // ── Field coverage: data present in the source XML must reach the CSV ─────────
  // One assertion per gap found by auditing the CSV against the source notices (and, for the
  // legacy formats, the XSDs under 01-domain/src/main/resources; for eForms, the official SDK
  // fields.json vendored under 01-domain/src/main/resources/eforms).

  test("r209: a multi-paragraph SHORT_DESCR is exported whole, paragraphs space-separated") {
    r209Rows("R2.0.9.S05.E01", "680640-2023.xml").map { rows =>
      val d = rows.head("short_description")
      expect(d.startsWith("Het ScappucciLab van de TU Delft")) and
      expect(d.contains("te verbeteren. Veel componenten")) and
      expect(d.endsWith("componenten van een fridge."))
    }
  }

  test("r209 award rows carry their lot's description, CPV, criteria, EU flag and estimate") {
    r209Rows("R2.0.9.S03.E01", "229068-2020.xml").map { rows =>
      val lot1 = rows.find(_("lot_number") == "1")
      expect(rows.size == 2) and
      expect(lot1.map(_("lot_description")).contains("Acquisition réfrigérateur à dilution (CF-DR).")) and
      expect(lot1.map(_("lot_cpv")).contains("38000000")) and
      expect(lot1.map(_("award_criteria_summary")).contains(
        "MEAT: Valeur technique 50%; Délais livraison/installation 10%; Price 40%")) and
      expect(lot1.map(_("relates_to_eu_project")).contains("false")) and
      expect(lot1.map(_("estimated_value")).contains("500000.00")) and
      expect(rows.forall(_("contract_type") == "Supplies"))
    }
  }

  test("r209: a value given as a range (VAL_RANGE_TOTAL LOW/HIGH) exports its lower bound") {
    r209Rows("R2.0.9.S03.E01", "131340-2019.xml").map { rows =>
      expect(rows.head("total_final_value") == "241500.00") and
      expect(rows.head("total_final_currency") == "EUR")
    }
  }

  test("r209: every member of an awarded group is exported, not just the first") {
    r209Rows("R2.0.9.S03.E01", "412877-2019.xml").map { rows =>
      val lot6 = rows.find(_("lot_number") == "6")
      expect(rows.size == 23) and
      expect(lot6.map(_("winner_name")).contains("Philips Healthcare; TBC X 3"))
    }
  }

  test("r209 VEAT: procedure type is recognised and a single award without value keeps the notice total") {
    r209Rows("R2.0.9.S05.E01", "245689-2022.xml").map { rows =>
      expect(rows.size == 1) and
      expect(rows.head("procedure_type") == "Negotiated without Publication") and
      expect(rows.head("total_final_value") == "1.00") and
      expect(rows.head("total_final_currency") == "EUR")
    }
  }

  test("r208 contract notice: one row per Annex B lot, full description, estimate from Section II.2.1") {
    r208RowsAt("R2.0.8.S03.E01", "116406-2018.xml").map { rows =>
      val lot1 = rows.find(_("lot_number") == "1")
      expect(rows.size == 8) and
      expect(rows.head("short_description").endsWith("compatible for BCS XP or the equivalent.")) and
      expect(rows.head("short_description").length > 800) and
      expect(lot1.map(_("lot_cpv")).contains("33696200")) and
      expect(lot1.exists(_("lot_description").startsWith("Reagents and calibrators for the basic hemostasis tests"))) and
      expect(rows.forall(_("estimated_value") == "26000000.00")) and
      expect(rows.forall(_("estimated_currency") == "MKD"))
    }
  }

  test("r208 contract notice: cpv_additional holds the notice's codes only, not the lots'") {
    r208RowsAt("R2.0.8.S03.E01", "348002-2017.xml").map { rows =>
      expect(rows.size == 7) and expect(rows.forall(_("cpv_additional") == "33696300"))
    }
  }

  test("r208 award notice: Annex D justification is exported with all its paragraphs") {
    r208Rows("255616-2016.xml").map { rows =>
      val j = rows.head("procedure_justification")
      expect(rows.head("procedure_type") == "Negotiated without Competition") and
      expect(j.startsWith("A research group of Leiden University")) and
      expect(j.endsWith("which is Leiden Cryogenics B.V."))
    }
  }

  test("r208: an award's initial estimate goes to estimated_value, never to total_final_value") {
    r208Rows("157242-2017.xml").map { rows =>
      expect(rows.head("total_final_value") == "") and
      expect(rows.head("estimated_value") == "430000") and
      expect(rows.head("estimated_currency") == "EUR")
    }
  }

  test("r208: the contracting authority is kept when it purchases on behalf of another") {
    r208Rows("85146-2017.xml").map { rows =>
      expect(rows.head("ca_name") ==
        "UK Shared Business Services Ltd; Science and Technology Facilities Council") and
      expect(rows.head("ca_town") == "Swindon")
    }
  }

  test("eForms: contract nature (BT-23) and buyer legal type label (BT-11)") {
    eformsRows("eforms-sdk-1.7", "207710-2024.xml").map { rows =>
      expect(rows.head("contract_type") == "Supplies") and
      expect(rows.head("authority_type") ==
        "Body governed by public law, controlled by a regional authority")
    }
  }

  test("eForms award rows: criteria, EU funds, additional CPV, previous notice, per-lot estimate") {
    eformsRows("eforms-sdk-1.12", "104729-2025.xml").map { rows =>
      val lot2 = rows.find(_("lot_number") == "LOT-0002")
      expect(rows.size == 2) and
      expect(lot2.map(_("estimated_value")).contains("450000")) and
      expect(lot2.map(_("award_criteria_summary")).contains(
        "MEAT: Quality 50%; Cost 25%; Quality 15%; Quality 10%")) and
      expect(rows.forall(_("relates_to_eu_project") == "false")) and
      expect(rows.forall(_("cpv_additional") == "38540000")) and
      expect(rows.forall(_("ref_notice_number") == "616977-2024"))
    }
  }

  test("eForms: award_date falls back on the contract conclusion date (BT-145)") {
    eformsRows("eforms-sdk-1.7", "1772-2024.xml").map { rows =>
      expect(rows.head("award_date") == "2023-12-18")
    }
  }

  test("eForms: the notice total is not repeated on every lot result") {
    eformsRows("eforms-sdk-1.7", "516080-2024.xml").map { rows =>
      expect(rows.size == 3) and
      expect(rows.map(_("total_final_value")).filter(_.nonEmpty) == List("3216205"))
    }
  }

  test("eForms: offers_received is the statistic typed 'tenders', not the first one listed") {
    eformsRows("eforms-sdk-1.11", "140903-2025.xml").map { rows =>
      expect(rows.head("offers_received") == "1")
    }
  }

  test("eForms contract notice: one row per lot with the lot's own data") {
    eformsRows("eforms-sdk-1.13", "370104-2025.xml").map { rows =>
      expect(rows.size == 6) and
      expect(rows.map(_("lot_number")) == (1 to 6).map(i => s"LOT-000$i").toList) and
      expect(rows.head("award_contract_title") == "Autószerelő szakma eszközei") and
      expect(rows.forall(_("lot_description").nonEmpty)) and
      expect(rows.forall(_("winner_name").isEmpty))
    }
  }

  // ── procedure_id: notices of one procedure share one value (official links only) ──

  test("r209: a transparency notice and the award notices that reference it share a procedure_id") {
    val files = List("519493-2022.xml", "428435-2023.xml", "680640-2023.xml")
    IO.blocking(files.map(f => r209.parser.XmlParser.parse(resource(s"R2.0.9.S05.E01/$f"))))
      .map(_.collect { case Right(n) => n })
      .flatMap(ns => r209Svc.toCSV(Stream.emits(ns)).compile.toList.map(rowsAsMaps))
      .map { rows =>
        expect(rows.size == 3) and
        expect(rows.map(_("procedure_id")).distinct == List("519493-2022"))
      }
  }

  test("eForms: procedure_id is the procedure identifier (BT-04), shared by notices of one procedure") {
    val files = List("124269-2025.xml", "305501-2025.xml")
    IO.blocking(files.map(f => eforms.parser.EFormsXmlParser.parse(resource(s"eforms-sdk-1.11/$f"))))
      .map(_.collect { case Right(n) => n })
      .flatMap(ns => eformsSvc.toCSV(Stream.emits(ns)).compile.toList.map(rowsAsMaps))
      .map { rows =>
        expect(rows.map(_("notice_oj_id")).distinct.size == 2) and
        expect(rows.map(_("procedure_id")).distinct == List("c3fa1095-3377-481e-a863-dd086f9cebca"))
      }
  }
