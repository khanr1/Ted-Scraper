package io.github.khanr1.tedscraper

import weaver.*

import io.github.khanr1.tedscraper.services.AwardsTable
import io.github.khanr1.tedscraper.services.AwardsTable.{Rates, VendorAliases}

/** `TedAwards.csv`: one row per awarded contract, canonical vendor, value in euros, flags
  * (pure, no fixtures).
  */
object AwardsTableSuite extends FunSuite:

  private val Award = "Contract Award Notice"
  private val Veat = "Voluntary Ex Ante Transparency Notice"

  // A 36-field TedNotice.csv data row with only the columns the awards table reads.
  private def row(
    id: String,
    procedure: String,
    date: String = "2024-05-01",
    noticeType: String = Award,
    lot: String = "",
    category: String = "dilution",
    winner: String = "Bluefors Oy",
    value: String = "500000",
    currency: String = "EUR",
    buyer: String = "Some University",
    title: String = "Dilution refrigerator",
    awardDate: String = "",
    cpv: String = "38000000"
  ): String =
    val f = Array.fill(36)("")
    f(1) = id; f(2) = noticeType; f(3) = date; f(5) = buyer; f(10) = title; f(12) = cpv
    f(18) = lot; f(23) = awardDate; f(24) = value; f(25) = currency; f(29) = winner
    f(34) = procedure; f(35) = category
    f.mkString(",")

  private val aliases = VendorAliases.parse(List(
    "# a comment",
    "vendor,winner_contains",
    "Bluefors,blue fors",
    "ICEoxford,iceoxford",
    "Oxford Instruments,oxford"
  ))
  private val rates = Rates.parse(List(
    "# a comment",
    "currency,year,units_per_eur",
    "PLN,2020,4",
    "PLN,2022,5",
    "SEK,2020,10"
  ))

  private val columns = AwardsTable.header.split(",").toList

  private def awards(rows: String*): List[Map[String, String]] =
    AwardsTable.build(rows, aliases, rates).map(l => columns.zip(l.split(",", -1)).toMap).toList

  // ── Vendor names ────────────────────────────────────────────────────────────

  test("an alias applies whatever the case, spaces and punctuation; the first one wins") {
    expect(aliases.vendor("BlueFors Cryogenics Oy Ltd.").contains("Bluefors")) and
    expect(aliases.vendor("Fa. BLUE-FORS").contains("Bluefors")) and
    expect(aliases.vendor("ICE Oxford Limited").contains("ICEoxford")) and
    expect(aliases.vendor("Oxford Instruments GmbH").contains("Oxford Instruments")) and
    expect(aliases.vendor("Unknown Maker GmbH").isEmpty)
  }

  test("the vendor column holds the canonical name and winner_name the published one") {
    val out = awards(row("1-2024", "p1", winner = "BLUEFORS OY"))
    expect(out.map(_("vendor")) == List("Bluefors")) and
    expect(out.map(_("winner_name")) == List("BLUEFORS OY"))
  }

  test("spellings of a winner without alias are reported under the most frequent one") {
    val out = awards(
      row("1-2024", "p1", winner = "Cryoworld BV", value = "1000"),
      row("2-2024", "p2", winner = "CRYOWORLD", value = "2000"),
      row("3-2024", "p3", winner = "Cryoworld BV", value = "3000"),
      row("4-2024", "p4", winner = "DE_Cryoworld B.V.", value = "4000")
    )
    expect(out.map(_("vendor")).distinct == List("Cryoworld BV"))
  }

  // ── Conversion ──────────────────────────────────────────────────────────────

  test("euros pass through; other currencies use the yearly rate of the award year") {
    expect(rates.toEur(BigDecimal(100), "EUR", 2024).contains(BigDecimal("100.00"))) and
    expect(rates.toEur(BigDecimal(1000), "PLN", 2020).contains(BigDecimal("250.00"))) and
    expect(rates.toEur(BigDecimal(1000), "PLN", 2022).contains(BigDecimal("200.00")))
  }

  test("a year without a rate uses the nearest earlier year, else the earliest known") {
    expect(rates.toEur(BigDecimal(1000), "PLN", 2021).contains(BigDecimal("250.00"))) and
    expect(rates.toEur(BigDecimal(1000), "PLN", 2026).contains(BigDecimal("200.00"))) and
    expect(rates.toEur(BigDecimal(1000), "PLN", 2015).contains(BigDecimal("250.00"))) and
    expect(rates.toEur(BigDecimal(1000), "XXX", 2020).isEmpty)
  }

  test("value_eur follows the award date, else the publication date; the value itself is kept as published") {
    val out = awards(
      row("1-2022", "p1", date = "2022-01-10", awardDate = "2020-12-20", value = "1000.00", currency = "PLN"),
      row("2-2022", "p2", date = "2022-01-10", value = "2000", currency = "PLN")
    )
    expect(out.map(_("award_year")) == List("2020", "2022")) and
    expect(out.map(_("value")) == List("1000.00", "2000")) and
    expect(out.map(_("value_eur")) == List("250.00", "400.00"))
  }

  // ── One row per awarded contract ────────────────────────────────────────────

  test("only award and transparency notices of the market categories give rows") {
    val out = awards(
      row("1-2024", "p1", noticeType = "Contract Notice"),
      row("2-2024", "p2", category = "other"),
      row("3-2024", "p3", category = "medical_cryostat"),
      row("4-2024", "p4", category = "other_vendor_product"),
      row("5-2024", "p5", category = "research_cryostat"),
      row("6-2024", "p6", category = "cryostat_unclear", value = "1000"),
      row("7-2024", "p7", category = "cryo_vendor", value = "2000")
    )
    expect(out.map(_("notice_oj_id")) == List("5-2024", "6-2024", "7-2024"))
  }

  test("an award notice replaces the transparency notice of the same procedure") {
    val out = awards(
      row("1-2024", "p1", date = "2024-01-10", noticeType = Veat, lot = "1"),
      row("2-2024", "p1", date = "2024-03-10")
    )
    expect(out.map(_("notice_oj_id")) == List("2-2024")) and
    expect(out.map(_("other_notices")) == List("1-2024")) and
    expect(out.map(_("flags")) == List(""))
  }

  test("a transparency notice alone gives a row, flagged") {
    val out = awards(row("1-2024", "p1", noticeType = Veat))
    expect(out.map(_("flags")) == List("transparency_notice"))
  }

  test("the latest award notice wins for a lot published twice") {
    val out = awards(
      row("1-2024", "p1", date = "2024-01-10", lot = "LOT-0001", value = "400000"),
      row("2-2024", "p1", date = "2024-06-10", lot = "1", value = "450000")
    )
    expect(out.map(_("notice_oj_id")) == List("2-2024")) and
    expect(out.map(_("value")) == List("450000"))
  }

  test("lots awarded in separate notices are all kept") {
    val out = awards(
      row("1-2024", "p1", date = "2024-01-10", lot = "1", value = "100000"),
      row("2-2024", "p1", date = "2024-06-10", lot = "2", value = "200000"),
      row("2-2024", "p1", date = "2024-06-10", lot = "3", value = "300000", category = "other")
    )
    expect(out.map(r => r("notice_oj_id") -> r("lot_number")) ==
      List("1-2024" -> "1", "2-2024" -> "2"))
  }

  test("notices of different procedures are never merged") {
    val out = awards(
      row("1-2024", "p1", value = "100000"),
      row("2-2024", "p2", value = "200000")
    )
    expect(out.size == 2)
  }

  // ── Flags ───────────────────────────────────────────────────────────────────

  test("a placeholder or missing value is flagged and not converted") {
    val out = awards(
      row("1-2024", "p1", value = "0.01"),
      row("2-2024", "p2", value = "1.00"),
      row("3-2024", "p3", value = "", currency = ""),
      row("4-2024", "p4", value = "5000", currency = "XXX")
    )
    expect(out.map(_("flags")) ==
      List("placeholder_value", "placeholder_value", "value_missing", "no_rate")) and
    expect(out.forall(_("value_eur").isEmpty))
  }

  test("winner, framework and upgrade flags") {
    val out = awards(
      row("1-2024", "p1", winner = "", value = "1000"),
      row("2-2024", "p2", winner = "A GmbH; B GmbH", value = "2000"),
      row("3-2024", "p3", title = "Rahmenvereinbarung Kryostate", value = "3000"),
      row("4-2024", "p4", title = "Upgrade of a dilution refrigerator", value = "4000"),
      row("5-2024", "p5", title = "Kryostat", cpv = "50421000", value = "5000")
    )
    expect(out.map(_("flags")) ==
      List("no_winner", "several_winners", "framework", "upgrade_or_service", "upgrade_or_service")) and
    expect(out.head("vendor").isEmpty)
  }

  test("same buyer, vendor and value in two procedures: all but the latest are possible duplicates") {
    val out = awards(
      row("1-2024", "p1", date = "2024-01-10", winner = "Bluefors Oy", value = "280000.00"),
      row("2-2024", "p2", date = "2024-03-10", winner = "BlueFors Cryogenics", value = "280000"),
      row("3-2024", "p3", date = "2024-04-10", winner = "Bluefors Oy", value = "280000", buyer = "Other University")
    )
    expect(out.map(_("flags")) == List("possible_duplicate", "", ""))
  }

  test("every row has the columns of the header") {
    val out = AwardsTable.build(List(row("1-2024", "p1")), aliases, rates)
    expect(out.forall(_.split(",", -1).length == columns.size)) and expect(columns.size == 23)
  }
