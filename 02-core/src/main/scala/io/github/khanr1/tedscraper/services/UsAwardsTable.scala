package io.github.khanr1.tedscraper
package services

import java.util.regex.Pattern

import io.github.khanr1.tedscraper.services.AwardsTable.{Candidate, Rates, VendorAliases}
import io.github.khanr1.tedscraper.services.eforms.EFormsNoticeService
import io.github.khanr1.tedscraper.usaspending.UsAward

/** Builds `UsAwards.csv`: the US federal contracts of the research-cryostat market, in the
  * columns of `TedAwards.csv` — so the two files can be stacked — followed by the two US
  * classification codes, `psc` and `naics`. `cpv` stays empty: the US codes are another system.
  *
  * The same rules apply as for the TED awards ([[AwardsTable.render]]): the category
  * ([[MarketCategory]]), the vendor names, the conversion to euros at the ECB yearly average and
  * the flags. What differs:
  *
  *   - `value` is the amount obligated so far, in US dollars. A contract is modified over time,
  *     so this is the figure at the last sync, not necessarily the figure at signature.
  *   - `procedure_id` is the solicitation number when the record gives one, else the contract
  *     number; `notice_oj_id` is the contract number; `other_notices` is the parent contract of
  *     an order.
  *   - there is no publication date: `award_date` is the date of signature.
  */
object UsAwardsTable:

  val header: String = AwardsTable.header + ",psc,naics"

  // Flags only this source has.
  val SoleSource       = "sole_source"
  val DeliveryOrder    = "delivery_order"
  val ResearchContract = "research_contract"
  val Deobligated      = "deobligated"

  private def re(pattern: String): Pattern = Pattern.compile(pattern, Pattern.CASE_INSENSITIVE)

  // Buyers whose cryostats are histology instruments unless the text says otherwise.
  private val medicalBuyer = re(
    """veterans|health|medical|hospital|disease control|food and drug|\bNIH\b|indian affairs"""
  )

  // Agencies and offices that buy for physics laboratories. Their records often say no more
  // than "CRYOSTAT". (NOAA's Western Acquisition Division buys for the NIST laboratories in
  // Boulder; Adelphi is the Army Research Laboratory.)
  private val researchBuyer = re(
    """standards and technology|\bNIST\b|aeronautics and space|\bNASA\b|naval research lab""" +
      """|office of naval research|\bAFRL\b|army research|adelphi|\bNIWC\b|department of energy""" +
      """|energy technology|smithsonian|science foundation|oceanic and atmospheric|geological survey"""
  )

  // The Defense Logistics Agency is a supply depot: its "cryostats" are spare parts of infrared
  // seekers and consumables for military hospitals, never a laboratory instrument.
  private val depotBuyer = re("""defense logistics""")

  // Records are in upper case, so "MK" has lost the difference between millikelvin and an order
  // number ("PO # 263-MK-700561"): it only counts after a figure ("100 MK").
  private val strayMk = Pattern.compile("""(?<![0-9] ?)\bMK\b""")

  // Not competed: B not available for competition, C not competed, G not competed under the
  // simplified procedure, NDO non-competitive delivery order.
  private val notCompeted = Set("B", "C", "G", "NDO")

  private def plain(n: BigDecimal): String = n.bigDecimal.toPlainString

  /** Goods have a four-digit code; services start with a letter, `A` being research. */
  private def isResearchCode(psc: String): Boolean = psc.startsWith("A")
  private def isServiceCode(psc: String): Boolean = psc.headOption.exists(_.isLetter) && !isResearchCode(psc)

  def category(a: UsAward): String =
    val buyer = List(a.subAgency, a.office).filter(_.nonEmpty).mkString(" ")
    val buyerAndAgency = s"${a.agency} $buyer"
    // 65.. medical, dental and veterinary equipment; Q.. medical services.
    val medicalCode =
      a.psc.startsWith("65") || a.psc.startsWith("Q") || medicalBuyer.matcher(buyerAndAgency).find()
    val text = strayMk.matcher(a.description).replaceAll(" ")
    val category = MarketCategory.classify(
      MarketCategory.Subject(
        text = text,
        titles = text,
        buyer = buyer,
        winner = a.recipient,
        medicalCode = medicalCode,
        // 68.. chemicals: "dilution" is then a reagent, as under a medical code.
        reagentCode = medicalCode || a.psc.startsWith("68"),
        researchBuyer = researchBuyer.matcher(buyerAndAgency).find()
      )
    )
    if category == MarketCategory.CryostatUnclear && depotBuyer.matcher(buyerAndAgency).find() then
      MarketCategory.Other
    else category

  private def candidate(a: UsAward, category: String): Candidate =
    val buyer = List(a.subAgency, a.office).filter(_.nonEmpty).distinct.mkString(" – ")
    Candidate(
      procedureId = if a.solicitationId.nonEmpty then a.solicitationId else a.piid,
      lotNumber = "",
      category = category,
      awardDate = a.dateSigned,
      publicationDate = "",
      buyer = if buyer.nonEmpty then buyer else a.agency,
      buyerCountry = "US",
      contractTitle = a.description,
      lotTitle = "",
      code = "",
      winner = a.recipient,
      winnerCountry = EFormsNoticeService.toAlpha2(a.recipientCountry),
      offers = a.offersReceived,
      procedureType = a.extentCompetedDescription,
      value = a.totalObligation.fold("")(plain),
      currency = "USD",
      text = a.description,
      serviceCode = isServiceCode(a.psc),
      noticeId = a.piid,
      noticeType = a.awardType,
      otherNotices = Vector(a.parentPiid).filter(_.nonEmpty),
      lowValueFlag = Deobligated,
      sourceFlags = List(
        Option.when(notCompeted(a.extentCompeted))(SoleSource),
        Option.when(a.parentPiid.nonEmpty)(DeliveryOrder),
        Option.when(isResearchCode(a.psc))(ResearchContract)
      ).flatten,
      extraCells = List(a.psc, a.naics)
    )

  /** The data rows of `UsAwards.csv` (no header — see [[header]]), oldest signature first. Only
    * the categories of [[AwardsTable.categories]] are kept.
    */
  def build(awards: Seq[UsAward], aliases: VendorAliases, rates: Rates): Seq[String] =
    val kept = awards.toVector
      .map(a => a -> category(a))
      .filter((_, c) => AwardsTable.categories(c))
      .sortBy((a, _) => (a.dateSigned, a.awardId))
    AwardsTable.render(kept.map(candidate), aliases, rates)
