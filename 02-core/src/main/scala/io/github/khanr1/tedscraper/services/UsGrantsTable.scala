package io.github.khanr1.tedscraper
package services

import java.util.regex.Pattern

import io.github.khanr1.tedscraper.services.AwardsTable.Rates
import io.github.khanr1.tedscraper.usaspending.UsGrant

/** Builds `UsGrants.csv`: the US federal grants whose text names a dilution refrigerator or a
  * research cryostat. This is the other half of the US market, the one `UsAwards.csv` cannot
  * show: a university buys its instrument with grant money, from a supplier it chooses itself,
  * and no public record names that supplier or the price.
  *
  * So this file is not a list of sales. It tells who had money for such an instrument, when,
  * and from which agency:
  *
  *   - `amount_usd` is the whole grant so far — the instrument, and often salaries and running
  *     costs too. Never add it to the values of `UsAwards.csv`.
  *   - `equipment_grant` marks the grants that pay for the instrument itself (an
  *     instrumentation programme, "acquisition of a …", or a title that is the instrument);
  *     for those the amount is close to a price. Without the flag the grant is research that
  *     only mentions the instrument.
  *   - `company_recipient` marks a grant to a firm — development money for a supplier (SBIR and
  *     the like), never a purchase.
  *   - `mention` is the passage of the text that names the instrument.
  */
object UsGrantsTable:

  val header: String = List(
    "grant_id", "category", "flags", "award_year", "award_date", "start_date", "end_date",
    "recipient", "recipient_state", "agency", "office", "program",
    "amount_usd", "amount_eur", "description", "mention"
  ).mkString(",")

  val EquipmentGrant = "equipment_grant"

  /** The categories kept. A grant has no vendor, so `cryo_vendor` does not apply. */
  val categories: Set[String] =
    Set(MarketCategory.Dilution, MarketCategory.ResearchCryostat, MarketCategory.CryostatUnclear)

  private def re(pattern: String): Pattern = Pattern.compile(pattern, Pattern.CASE_INSENSITIVE)

  val CompanyRecipient = "company_recipient"

  // What `mention` quotes.
  private val instrumentWords =
    """dilution (refrigerator|fridge|unit|cryostat)|cryostat|cryogen[- ]free|adiabatic demagnetization""" +
      """|physical propert(y|ies) measurement system|\bPPMS\b|millikelvin|\b[0-9]+ ?mK\b"""
  private val instrument = re(instrumentWords)

  // The Defense University Research Instrumentation Program pays for instruments and nothing else.
  private val instrumentationProgramme = re("""\bDURIP\b|university research instrumentation""")

  // "Acquisition of a … dilution refrigerator": the buying word, then the instrument close by.
  private val bought = re(s"""\\b(acqui[sr]|purchas|procur)\\w*\\b.{0,120}?($instrumentWords)""")

  // A title that is the instrument ("CRYOGEN-FREE DILUTION REFRIGERATOR FOR QUANTUM NETWORKS"):
  // the instrument's noun before what it is for. Only for a record that is a title and no more
  // — in an abstract the same words describe the research.
  private val instrumentNoun = re("""refrigerator|fridge|cryostat|measurement system|\bPPMS\b|probe station""")
  private val purpose = re(""" (for|of|to|in|using|with integrated) """)
  private val development = re("""develop|technolog|novel|\bSBIR\b|\bSTTR\b|design|prototype|heat switch""")
  private val titleOnly = 400

  private def isTheInstrument(description: String): Boolean =
    description.length <= titleOnly && !development.matcher(description).find() && {
      val p = purpose.matcher(description)
      val head = if p.find() then description.substring(0, p.start()) else description
      instrumentNoun.matcher(head).find()
    }

  // A firm by its legal form — unless it is the research corporation of a university.
  private val company = re("""\b(inc|llc|l\.l\.c|corp|corporation|company|ltd|co)\b\.?$|\b(inc|llc|corp)\b""")

  private val descriptionLength = 500
  private val mentionMargin = 140

  private def shortened(text: String): String =
    if text.length <= descriptionLength then text else text.take(descriptionLength) + " […]"

  private def mention(text: String): String =
    val m = instrument.matcher(text)
    if !m.find() then ""
    else
      val from = math.max(0, m.start() - mentionMargin)
      val to = math.min(text.length, m.end() + mentionMargin)
      (if from > 0 then "… " else "") + text.substring(from, to).trim + (if to < text.length then " …" else "")

  // "MRI:" at the head of a National Science Foundation grant is its Major Research
  // Instrumentation programme, not a scanner.
  private val majorResearchInstrumentation = re("""\bMRI(?= ?(:|-|/|track|consortium|collaborative))""")

  private val magneticResonance = re("""\bNMR\b|nuclear magnetic resonance""")

  def category(g: UsGrant): String =
    val agencies = s"${g.agency} ${g.subAgency}"
    val medical = UsAwardsTable.medicalBuyer.matcher(agencies).find()
    val text = if medical then g.description else majorResearchInstrumentation.matcher(g.description).replaceAll(" ")
    val category = MarketCategory.classify(
      MarketCategory.Subject(
        text = text,
        // The title comes first; the abstract after it is a long description.
        titles = text.take(300),
        buyer = g.recipient,
        winner = "",
        medicalCode = medical,
        reagentCode = medical,
        // A grant is research money: outside the medical agencies its cryostat is a research one.
        researchBuyer = !medical
      )
    )
    // The cryostat of an NMR spectrometer holds its magnet: another instrument, another market.
    if category != MarketCategory.Dilution && magneticResonance.matcher(text.take(300)).find() then
      MarketCategory.Other
    else category

  /** The data rows of `UsGrants.csv` (no header — see [[header]]), oldest first. */
  def build(grants: Seq[UsGrant], rates: Rates): Seq[String] =
    grants.toVector
      .map(g => g -> category(g))
      .filter((_, c) => categories(c))
      .sortBy((g, _) => (g.dateSigned, g.awardId))
      .map { (g, category) =>
        val year = g.dateSigned.take(4).toIntOption
        val amountEur = for
          amount <- g.totalObligation
          y <- year
          eur <- rates.toEur(amount, "USD", y)
        yield eur
        val toCompany = company.matcher(g.recipient).find() &&
          !UsAwardsTable.researchPartner.matcher(g.recipient).find()
        val buysIt = instrumentationProgramme.matcher(g.description).find() ||
          bought.matcher(g.description).find() || isTheInstrument(g.description)
        val flags = List(
          Option.when(buysIt && !toCompany)(EquipmentGrant),
          Option.when(toCompany)(CompanyRecipient),
          Option.when(g.totalObligation.isEmpty)(AwardsTable.ValueMissing),
          Option.when(g.totalObligation.nonEmpty && amountEur.isEmpty)(AwardsTable.NoRate)
        ).flatten
        List(
          if g.fain.nonEmpty then g.fain else g.awardId,
          category,
          flags.mkString("; "),
          year.fold("")(_.toString),
          g.dateSigned,
          g.startDate,
          g.endDate,
          g.recipient,
          g.recipientState,
          if g.subAgency.nonEmpty then g.subAgency else g.agency,
          g.office,
          g.program,
          g.totalObligation.fold("")(AwardsTable.plain),
          amountEur.fold("")(AwardsTable.plain),
          shortened(g.description),
          mention(g.description)
        ).map(AwardsTable.escape).mkString(",")
      }
