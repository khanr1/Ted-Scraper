package io.github.khanr1.tedscraper
package services

import java.util.regex.Pattern

import io.github.khanr1.tedscraper.services.AwardsTable.{Candidate, Rates, VendorAliases}
import io.github.khanr1.tedscraper.services.eforms.EFormsNoticeService
import io.github.khanr1.tedscraper.usaspending.{UsAward, UsSubaward}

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
  *
  * Subawards are rows of the same table, flagged `subaward`: what a university, a national
  * laboratory or a contractor paid a supplier out of a federal contract or grant. There the
  * buyer is that prime recipient (followed by the agency whose money it is), `procedure_id` the
  * prime award, `notice_oj_id` the number the prime gave the subaward, and `psc`/`naics` stay
  * empty — the codes in the record describe the prime award, not the purchase. One subaward
  * number can have several rows: each is one report, with its own date and amount.
  */
object UsAwardsTable:

  val header: String = AwardsTable.header + ",psc,naics"

  // Flags only this source has.
  val SoleSource       = "sole_source"
  val DeliveryOrder    = "delivery_order"
  val ResearchContract = "research_contract"
  val Deobligated      = "deobligated"
  val Subaward         = "subaward"

  private def re(pattern: String): Pattern = Pattern.compile(pattern, Pattern.CASE_INSENSITIVE)

  // Buyers whose cryostats are histology instruments unless the text says otherwise.
  private[services] val medicalBuyer = re(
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

  // A subaward to a university, a hospital or a research institute is a share of the research,
  // not a purchase: the description may name a cryostat, but nobody sold one.
  private[services] val researchPartner = re(
    """universit|\buniv\b|college|institute of technology|school|regents|trustees|academy""" +
      """|research foundation|research institute|institute for|hospital|clinic|medical center"""
  )

  // The "cryostat" a missile maker subcontracts is the Joule-Thomson cooler of an infrared
  // seeker, bought by the thousand: the same reasoning as for the depot, one tier down.
  private val seekerBuyer = re("""raytheon|lockheed martin|javelin""")
  private val seekerAgency = re("""missile defense""")

  // Some subaward descriptions are whole documents; a table cell holds the beginning.
  private val titleLength = 1000
  private def title(description: String): String =
    if description.length <= titleLength then description else description.take(titleLength) + " […]"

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

  def category(s: UsSubaward): String =
    if researchPartner.matcher(s.recipient).find() then MarketCategory.Other
    else
      val agencies = s"${s.agency} ${s.subAgency}"
      val medicalCode =
        s.primePsc.startsWith("65") || s.primePsc.startsWith("Q") || medicalBuyer.matcher(agencies).find()
      val text = strayMk.matcher(s.description).replaceAll(" ")
      val category = MarketCategory.classify(
        MarketCategory.Subject(
          text = text,
          titles = text.take(300),
          buyer = s.primeRecipient,
          winner = s.recipient,
          medicalCode = medicalCode,
          reagentCode = medicalCode,
          researchBuyer = researchBuyer.matcher(agencies).find()
        )
      )
      val seekerPart =
        (seekerBuyer.matcher(s.primeRecipient).find() || seekerAgency.matcher(s.subAgency).find()) &&
          !MarketCategory.isResearchMaker(s.recipient)
      val cryostat = category == MarketCategory.CryostatUnclear || category == MarketCategory.ResearchCryostat
      if cryostat && seekerPart then MarketCategory.Other else category

  private def candidate(s: UsSubaward, category: String): Candidate =
    Candidate(
      procedureId = s.primeAwardId,
      lotNumber = "",
      category = category,
      awardDate = s.date,
      publicationDate = "",
      buyer = List(s.primeRecipient, s.subAgency).filter(_.nonEmpty).mkString(" – "),
      buyerCountry = "US",
      contractTitle = title(s.description),
      lotTitle = "",
      code = "",
      winner = s.recipient,
      winnerCountry = EFormsNoticeService.toAlpha2(s.recipientCountry),
      offers = "",
      procedureType = "",
      value = s.amount.fold("")(plain),
      currency = "USD",
      text = s.description,
      serviceCode = false,
      noticeId = s.subawardId,
      noticeType = s.subawardType,
      otherNotices = Vector.empty,
      lowValueFlag = Deobligated,
      sourceFlags = List(Subaward),
      extraCells = List("", "")
    )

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

  /** The data rows of `UsAwards.csv` (no header — see [[header]]), oldest first. Only the
    * categories of [[AwardsTable.categories]] are kept. Subaward rows that are equal in every
    * field are one record.
    */
  def build(
      awards: Seq[UsAward],
      aliases: VendorAliases,
      rates: Rates,
      subawards: Seq[UsSubaward] = Nil
  ): Seq[String] =
    val direct = awards.toVector
      .map(a => a -> category(a))
      .filter((_, c) => AwardsTable.categories(c))
      .map((a, c) => (a.dateSigned, a.awardId, candidate(a, c)))
    val under = subawards.toVector.distinct
      .map(s => s -> category(s))
      .filter((_, c) => AwardsTable.categories(c))
      .map((s, c) => (s.date, s"${s.primeAwardId} ${s.subawardId}", candidate(s, c)))
    // The amount last, so that the reports of one subaward on one day keep a fixed order.
    val ordered = (direct ++ under).sortBy((date, id, c) => (date, id, c.value))
    AwardsTable.render(ordered.map(_._3), aliases, rates)
