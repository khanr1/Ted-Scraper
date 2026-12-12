package io.github.khanr1.tedscraper

import cats.effect.IO
import weaver.*

import io.github.khanr1.tedscraper.services.{AwardsTable, UsAwardsTable}
import io.github.khanr1.tedscraper.services.AwardsTable.{Rates, VendorAliases}
import io.github.khanr1.tedscraper.usaspending.{UsAward, UsSubaward}
import io.github.khanr1.tedscraper.usaspending.UsAwardFixtures.{award, subaward}

object UsAwardsTableSuite extends SimpleIOSuite:

  private val aliases = VendorAliases.parse(List("vendor,winner_contains", "Bluefors,bluefors"))
  private val rates = Rates.parse(List("currency,year,units_per_eur", "USD,2024,1.0824", "USD,2023,1.0813"))

  private val columns = UsAwardsTable.header.split(",").toList

  /** The cells of a CSV line; a cell in double quotes may hold commas and doubled quotes. */
  private def cellsOf(line: String): List[String] =
    val cells = List.newBuilder[String]
    val cell = new StringBuilder
    var quoted = false
    var i = 0
    while i < line.length do
      val c = line.charAt(i)
      if quoted then
        if c == '"' && i + 1 < line.length && line.charAt(i + 1) == '"' then { cell += '"'; i += 1 }
        else if c == '"' then quoted = false
        else cell += c
      else if c == '"' then quoted = true
      else if c == ',' then { cells += cell.result(); cell.clear() }
      else cell += c
      i += 1
    cells += cell.result()
    cells.result()

  /** The rows of the table, each as column name -> cell. */
  private def table(awards: UsAward*): List[Map[String, String]] =
    UsAwardsTable.build(awards, aliases, rates).toList.map { line =>
      val cells = cellsOf(line)
      assert(cells.size == columns.size, s"${cells.size} cells for ${columns.size} columns: $line")
      columns.zip(cells).toMap
    }

  private def flags(row: Map[String, String]): Set[String] =
    row("flags").split("; ").filter(_.nonEmpty).toSet

  pureTest("the columns are those of TedAwards.csv followed by psc and naics") {
    expect(UsAwardsTable.header == AwardsTable.header + ",psc,naics") and expect(columns.size == 25)
  }

  pureTest("a dilution refrigerator bought by NIST: every column") {
    val rows = table(
      award(
        piid = "1333ND24PNB680433",
        description = "PURCHASE 2 DILUTION REFRIGERATORS.",
        dateSigned = "2024-06-13",
        totalObligation = Some(BigDecimal("729305.06")),
        recipient = "BLUEFORS INC",
        offersReceived = "3",
        extentCompetedDescription = "COMPETED UNDER SAP",
        extentCompeted = "F",
        solicitationId = "1333ND24QNB680375",
        psc = "4110",
        naics = "334516"
      )
    )
    expect(
      rows == List(
        Map(
          "procedure_id" -> "1333ND24QNB680375",
          "lot_number" -> "",
          "category" -> "dilution",
          "award_year" -> "2024",
          "award_date" -> "2024-06-13",
          "publication_date" -> "",
          "buyer" -> "National Institute of Standards and Technology – DEPT OF COMMERCE NIST",
          "buyer_country" -> "US",
          "contract_title" -> "PURCHASE 2 DILUTION REFRIGERATORS.",
          "lot_title" -> "",
          "cpv" -> "",
          "vendor" -> "Bluefors",
          "winner_name" -> "BLUEFORS INC",
          "vendor_country" -> "US",
          "offers_received" -> "3",
          "procedure_type" -> "COMPETED UNDER SAP",
          "value" -> "729305.06",
          "currency" -> "USD",
          // 729305.06 / 1.0824
          "value_eur" -> "673785.16",
          "flags" -> "",
          "notice_oj_id" -> "1333ND24PNB680433",
          "notice_type" -> "PURCHASE ORDER",
          "other_notices" -> "",
          "psc" -> "4110",
          "naics" -> "334516"
        )
      )
    )
  }

  pureTest("a name with a comma stays one cell") {
    val rows = table(award(description = "Dilution refrigerator, cryogen-free", recipient = "CRYOMAGNETICS, INC."))
    expect(rows.map(_("winner_name")) == List("CRYOMAGNETICS, INC.")) and
      expect(rows.map(_("contract_title")) == List("Dilution refrigerator, cryogen-free"))
  }

  pureTest("without a solicitation number the contract number identifies the procedure") {
    val rows = table(award(piid = "FA875122C0007", description = "Dilution refrigerator"))
    expect(rows.map(_("procedure_id")) == List("FA875122C0007"))
  }

  pureTest("the flags only the US record can tell") {
    val rows = table(
      award(
        awardId = "A1",
        description = "Cryostat for optical spectroscopy",
        extentCompeted = "G",
        totalObligation = Some(BigDecimal("100000"))
      ),
      award(
        awardId = "A2",
        description = "Dilution refrigerator",
        parentPiid = "N0001420D0001",
        totalObligation = Some(BigDecimal("200000"))
      ),
      award(
        awardId = "A3",
        description = "SBIR Phase II: compact dilution refrigerator",
        psc = "AJ11",
        totalObligation = Some(BigDecimal("300000"))
      ),
      award(awardId = "A4", description = "Dilution refrigerator", totalObligation = Some(BigDecimal("0.0"))),
      award(awardId = "A5", description = "Repair of dilution refrigerator", psc = "J066"),
      award(awardId = "A6", description = "Dilution refrigerator", totalObligation = None)
    )
    expect(flags(rows(0)) == Set("sole_source")) and
      expect(flags(rows(1)) == Set("delivery_order")) and expect(rows(1)("other_notices") == "N0001420D0001") and
      expect(flags(rows(2)) == Set("research_contract")) and
      expect(flags(rows(3)) == Set("deobligated")) and expect(rows(3)("value_eur") == "") and
      expect(flags(rows(4)) == Set("upgrade_or_service")) and
      expect(flags(rows(5)) == Set("value_missing")) and expect(rows(5)("value") == "") and
      expect(rows(5)("currency") == "")
  }

  pureTest("only the research-cryostat categories are kept") {
    val rows = table(
      award(awardId = "A1", description = "Dilution refrigerator", recipient = "BLUEFORS OY", recipientCountry = "FIN"),
      // A histology cryostat for a hospital.
      award(
        awardId = "A2",
        description = "THERMO CRYOSTATS FOR VISN 22",
        subAgency = "Department of Veterans Affairs",
        office = "NETWORK CONTRACT OFFICE 22",
        psc = "6640"
      ),
      // The same word under a medical equipment code.
      award(awardId = "A3", description = "CRYOSTAT, MICROTOME", psc = "6515"),
      // A cryostat maker's other products, and something unrelated.
      award(awardId = "A4", description = "Plasma etcher", recipient = "OXFORD INSTRUMENTS AMERICA, INC."),
      award(awardId = "A5", description = "Road base gravel", recipient = "MAYBELL ENTERPRISES, INC.")
    )
    expect(rows.map(_("category")) == List("dilution")) and expect(rows.head("vendor_country") == "FI")
  }

  pureTest("one-word records: the buyer decides between a laboratory cryostat and a spare part") {
    def cryostat(id: String, subAgency: String, office: String, psc: String = "6640") =
      award(awardId = id, piid = id, description = "CRYOSTAT", subAgency = subAgency, office = office, psc = psc)
    val rows = table(
      cryostat("A1", "National Institute of Standards and Technology", "DEPT OF COMMERCE NIST"),
      cryostat("A2", "Department of the Navy", "NAVAL RESEARCH LABORATORY"),
      // The Boulder laboratories of NIST buy through NOAA.
      cryostat("A3", "National Oceanic and Atmospheric Administration", "WESTERN ACQUISITION DIVISION"),
      // A buyer that says nothing either way.
      cryostat("A4", "Department of the Air Force", "FA3010 81 CONS"),
      // Seeker spare parts and hospital consumables.
      cryostat("A5", "Defense Logistics Agency", "DLA AVIATION", psc = "5860"),
      cryostat("A6", "Defense Logistics Agency", "DLA TROOP SUPPORT")
    )
    expect(
      rows.map(r => r("notice_oj_id") -> r("category")) == List(
        "A1" -> "research_cryostat",
        "A2" -> "research_cryostat",
        "A3" -> "research_cryostat",
        "A4" -> "cryostat_unclear"
      )
    )
  }

  pureTest("MK in an order number is not millikelvin; after a figure it is") {
    val rows = table(
      award(
        awardId = "A1",
        piid = "A1",
        description = "SERVICE AGREEMENT FOR LEICA CRYOSTAT CM1900. PREVIOUS PO # 263-MK-700561",
        subAgency = "National Institutes of Health",
        office = "NIDDK"
      ),
      award(awardId = "A2", piid = "A2", description = "100 MK ADR REFRIGERATOR SYSTEM"),
      award(awardId = "A3", piid = "A3", description = "MKT 50 MILLIKELVIN-THERMOMETER")
    )
    expect(rows.map(r => r("notice_oj_id") -> r("category")) == List("A2" -> "dilution"))
  }

  pureTest("rows are oldest signature first, and the same purchase twice is flagged on the earlier row") {
    def fridge(id: String, signed: String) = award(
      awardId = id,
      piid = id,
      description = "Dilution refrigerator",
      dateSigned = signed,
      recipient = "BLUEFORS INC",
      totalObligation = Some(BigDecimal("600000"))
    )
    val rows = table(fridge("P2", "2024-09-11"), fridge("P1", "2023-09-21"))
    expect(rows.map(_("notice_oj_id")) == List("P1", "P2")) and
      expect(flags(rows(0)) == Set("possible_duplicate")) and expect(flags(rows(1)).isEmpty) and
      // Each at the rate of its own year.
      expect(rows.map(_("value_eur")) == List("554887.64", "554323.73"))
  }

  // ── Subawards ───────────────────────────────────────────────────────────────

  private def tableWith(awards: Seq[UsAward], subawards: Seq[UsSubaward]): List[Map[String, String]] =
    UsAwardsTable.build(awards, aliases, rates, subawards).toList.map { line =>
      val cells = cellsOf(line)
      assert(cells.size == columns.size, s"${cells.size} cells for ${columns.size} columns: $line")
      columns.zip(cells).toMap
    }

  test("a subaward is a row of the same table: the prime recipient buys, the sub-awardee sells") {
    val row = tableWith(Nil, List(subaward())).head
    IO(
      expect(row("procedure_id") == "CONT_AWD_0001_9700_FA870215D0001_9700") and
        expect(row("notice_oj_id") == "7000619031") and expect(row("notice_type") == "sub-contract") and
        expect(row("buyer") == "MASSACHUSETTS INSTITUTE OF TECHNOLOGY – Department of the Air Force") and
        expect(row("buyer_country") == "US") and expect(row("vendor") == "Bluefors") and
        expect(row("winner_name") == "BLUEFORS INC") and expect(row("vendor_country") == "US") and
        expect(row("award_date") == "2024-06-27") and expect(row("value") == "2232284.76") and
        expect(row("currency") == "USD") and expect(row("value_eur") == "2062347.34") and
        // "LABORATORY EQUIPMENT" says nothing: the row is in the table for its vendor only.
        expect(row("category") == "cryo_vendor") and expect(flags(row) == Set("subaward")) and
        // The codes of the record are the prime contract's (here research and development).
        expect(row("psc") == "") and expect(row("naics") == "")
    )
  }

  test("the subaward's own words decide its category; alpha-2 country codes are kept") {
    val rows = tableWith(
      Nil,
      List(
        subaward(subawardId = "S1", description = "DILUTION REFRIGERATOR SYSTEM", subawardType = "sub-grant",
          recipient = "BLUEFORS OY", recipientCountry = "FI", primeRecipient = "HRL LABORATORIES, LLC"),
        subaward(subawardId = "S2", description = "SPECIAL MODEL ST-500 CRYOSTAT DEWAR", recipient = "JANIS RESEARCH COMPANY, LLC",
          primeRecipient = "THE AEROSPACE CORPORATION", date = "2024-07-01", amount = Some(BigDecimal("152810")))
      )
    )
    IO(
      expect(rows.map(_("category")) == List("dilution", "research_cryostat")) and
        expect(rows.head("vendor_country") == "FI") and expect(rows.head("notice_type") == "sub-grant") and
        expect(rows.forall(r => flags(r)("subaward")))
    )
  }

  test("a subaward to a university or a hospital is a share of the research, not a sale") {
    val rows = tableWith(
      Nil,
      List(
        subaward(subawardId = "S1", subawardType = "sub-grant", recipient = "CALIFORNIA INSTITUTE OF TECHNOLOGY",
          description = "RESEARCH ON QUBITS IN A DILUTION REFRIGERATOR"),
        subaward(subawardId = "S2", subawardType = "sub-grant", recipient = "YALE UNIV",
          description = "DILUTION REFRIGERATOR MEASUREMENTS"),
        subaward(subawardId = "S3", recipient = "RUSH UNIVERSITY MEDICAL CENTER", description = "CRYOSTAT SECTIONS")
      )
    )
    IO(expect(rows.isEmpty))
  }

  test("the cryostat a missile maker subcontracts is a seeker cooler, unless a laboratory supplier sells it") {
    def under(prime: String, subAgency: String, recipient: String, description: String) =
      subaward(subawardId = recipient.take(6), primeRecipient = prime, subAgency = subAgency, recipient = recipient,
        description = description)
    val army = "Department of the Army"
    val rows = tableWith(
      Nil,
      List(
        under("RAYTHEON COMPANY", army, "MISSION SYSTEMS ORCHARD PARK INC", "CRYOSTATS, METALLIC TUBING, NRE - OTHER."),
        under("RAYTHEON/LOCKHEED MARTIN JAVELIN JOINT VENTURE", army, "THE HYMATIC ENGINEERING COMPANY LIMITED",
          "CRYOSTAT, SEEKER GAS LINE, INFRARED DETECTOR COOLING"),
        under("LOCKHEED MARTIN CORPORATION", "Missile Defense Agency", "BAE SYSTEMS INC", "BAE GAS BOTTLES CRYOSTAT"),
        under("SOME INTEGRATOR LLC", "Missile Defense Agency", "TECOMET INC.", "CRYOSTATS."),
        under("RAYTHEON COMPANY", army, "LAKE SHORE CRYOTRONICS, INC.", "ST-510 CRYOSTAT"),
        under("NORTHROP GRUMMAN SYSTEMS CORPORATION", army, "BLUEFORS INC", "MILESTONE EVENT")
      )
    )
    IO(
      expect(rows.map(r => r("winner_name") -> r("category")) == List(
        "BLUEFORS INC" -> "cryo_vendor",
        "LAKE SHORE CRYOTRONICS, INC." -> "research_cryostat"
      ))
    )
  }

  test("several reports of one subaward are several rows; the same report served twice is one") {
    val first = subaward(subawardId = "7000409391", date = "2018-04-26", amount = Some(BigDecimal("1161600")))
    val increase = subaward(subawardId = "7000409391", date = "2018-11-05", amount = Some(BigDecimal("451400")))
    val correction = subaward(subawardId = "7000409391", date = "2019-08-26", amount = Some(BigDecimal("-14917")))
    val rows = tableWith(Nil, List(increase, first, correction, first))
    IO(
      expect(rows.map(_("award_date")) == List("2018-04-26", "2018-11-05", "2019-08-26")) and
        expect(rows.map(_("value")) == List("1161600", "451400", "-14917")) and
        // A correction is not a price: it is copied, never converted.
        expect(rows(2)("value_eur") == "") and expect(flags(rows(2)) == Set("subaward", "deobligated"))
    )
  }

  test("contracts and subawards are sorted together, and a description that is a whole document is cut") {
    val contract = award(awardId = "CONT_AWD_X_1341_-NONE-_-NONE-", description = "DILUTION REFRIGERATOR",
      dateSigned = "2024-06-28")
    val long = "CRYOSTAT " + ("TISSUE PROCESSING PROTOCOL " * 200)
    val rows = tableWith(
      List(contract),
      List(subaward(description = "DILUTION REFRIGERATOR"), subaward(subawardId = "S9", date = "2024-07-30",
        description = long, recipient = "OXFORD INSTRUMENTS AMERICA, INC."))
    )
    IO(
      expect(rows.map(_("award_date")) == List("2024-06-27", "2024-06-28", "2024-07-30")) and
        expect(rows.map(r => flags(r)("subaward")) == List(true, false, true)) and
        expect(rows(2)("contract_title").length == 1004) and expect(rows(2)("contract_title").endsWith(" […]"))
    )
  }

