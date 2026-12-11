package io.github.khanr1.tedscraper
package services

import java.util.regex.Pattern

import scala.collection.immutable.SortedMap
import scala.math.BigDecimal.RoundingMode

/** Builds the analysis file, `TedAwards.csv`, from the finished rows of `TedNotice.csv`: one row
  * per awarded contract of the research-cryostat market, with a canonical vendor name and a value
  * in euros. `TedNotice.csv` stays the complete raw record — nothing here changes it.
  *
  * Which rows are kept:
  *
  *   - only award rows: contract award notices, and transparency notices (an announced intention
  *     to award) when the same lot has no award notice;
  *   - one notice per procedure × lot: the latest award notice that covers the lot wins, so a
  *     contract published several times is counted once. A notice that gives no lot number stands
  *     for the whole procedure;
  *   - only rows whose `category` is one of [[categories]].
  *
  * What is added to each row: `vendor` (see [[VendorAliases]]), `award_year`, `value_eur` (see
  * [[Rates]]) and `flags`, which says why a value is missing or should be read with care. A value
  * that is a placeholder (1 EUR, 0.01 EUR) is never converted.
  *
  * Procedures are told apart by TED's official links only (see [[ProcedureLinker]]), so the same
  * contract published twice with no link between the notices still gives two rows. Rows with the
  * same buyer, vendor and value are therefore flagged `possible_duplicate` — all but the latest —
  * and left in: two identical purchases do happen.
  */
object AwardsTable:

  /** The categories of [[MarketCategory]] that make up the research-cryostat market. */
  val categories: Set[String] = Set(
    MarketCategory.Dilution,
    MarketCategory.ResearchCryostat,
    MarketCategory.CryostatUnclear,
    MarketCategory.CryoVendor
  )

  val header: String = List(
    "procedure_id", "lot_number", "category",
    "award_year", "award_date", "publication_date",
    "buyer", "buyer_country",
    "contract_title", "lot_title", "cpv",
    "vendor", "winner_name", "vendor_country",
    "offers_received", "procedure_type",
    "value", "currency", "value_eur", "flags",
    "notice_oj_id", "notice_type", "other_notices"
  ).mkString(",")

  // Flags, joined with "; " in the `flags` column.
  val ValueMissing           = "value_missing"
  val PlaceholderValue       = "placeholder_value"
  val NoRate                 = "no_rate"
  val PossibleDuplicate      = "possible_duplicate"
  val Framework              = "framework"
  val UpgradeOrService       = "upgrade_or_service"
  val SeveralWinners         = "several_winners"
  val NoWinner               = "no_winner"
  val TransparencyNotice     = "transparency_notice"

  /** A value at or below this, in any currency, is a placeholder for "not disclosed". */
  private val placeholderLimit = BigDecimal(1)

  // ── Exchange rates ──────────────────────────────────────────────────────────

  /** Yearly average rates, in units of the currency per euro (the ECB convention). A year with
    * no rate for a currency — the running year, or a currency that has since joined the euro —
    * is converted at the nearest earlier year, else at the earliest one known.
    */
  final class Rates private (table: Map[String, SortedMap[Int, BigDecimal]]):
    def toEur(value: BigDecimal, currency: String, year: Int): Option[BigDecimal] =
      val eur =
        if currency == "EUR" then Some(value)
        else
          table.get(currency).flatMap { byYear =>
            byYear.rangeTo(year).lastOption.orElse(byYear.headOption).map((_, rate) => value / rate)
          }
      eur.map(_.setScale(2, RoundingMode.HALF_UP))

  object Rates:
    val empty: Rates = new Rates(Map.empty)

    /** Lines `currency,year,units_per_eur`; blank lines, `#` comments and the header are skipped. */
    def parse(lines: Seq[String]): Rates =
      val entries = dataLines(lines).flatMap { line =>
        ProcedureLinker.fields(line).map(_.trim) match
          case Vector(currency, year, rate) =>
            for
              y <- year.toIntOption
              r <- scala.util.Try(BigDecimal(rate)).toOption if r > 0
            yield (currency.toUpperCase, y, r)
          case _ => None
      }
      new Rates(
        entries.groupMap(_._1)(e => e._2 -> e._3).view.mapValues(v => SortedMap.from(v)).toMap
      )

  // ── Vendor names ────────────────────────────────────────────────────────────

  /** Maps the many spellings of a winner to one vendor name. An entry applies when the winner's
    * name contains its text — case, spaces and punctuation are ignored, so `blue fors` matches
    * "BlueFors Cryogenics Oy Ltd." — and the first entry that applies wins.
    */
  final class VendorAliases private (entries: Vector[(String, String)]):
    def vendor(winner: String): Option[String] =
      val name = VendorAliases.squash(winner)
      entries.collectFirst { case (contains, vendor) if name.contains(contains) => vendor }

  object VendorAliases:
    val empty: VendorAliases = new VendorAliases(Vector.empty)

    private def squash(s: String): String = s.toLowerCase.filter(_.isLetterOrDigit)

    /** Lines `vendor,winner_contains`; blank lines, `#` comments and the header are skipped. */
    def parse(lines: Seq[String]): VendorAliases =
      new VendorAliases(
        dataLines(lines).flatMap { line =>
          ProcedureLinker.fields(line).map(_.trim) match
            case Vector(vendor, contains) if vendor.nonEmpty && squash(contains).nonEmpty =>
              Some(squash(contains) -> vendor)
            case _ => None
        }.toVector
      )

  private def dataLines(lines: Seq[String]): Seq[String] =
    lines.map(_.trim).filter(l => l.nonEmpty && !l.startsWith("#")).filterNot { l =>
      val first = l.takeWhile(_ != ',').trim.toLowerCase
      first == "currency" || first == "vendor"
    }

  // Legal forms and the like, removed only to compare two spellings of a name.
  private val legalForm = Pattern.compile(
    """\b(gmbh\s*&\s*co\.?\s*kg|m?bh|gmbh|ag|oy|ltd|limited|inc|llc|b\.?v|s\.?a\.?s\.?u?|s\.?a\.?r\.?l""" +
      """|s\.?r\.?l|s\.\s?r\.\s?o|spol|sp\.?\s?z\s?o\.?\s?o|sp\.?\s?k|s\.?p\.?a|ab|aps|s\.?a|plc|co|kg""" +
      """|d\.?o\.?o|uab|sia|se|s\.?l\.?u?|gbr|e\.?v)\b""",
    Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE
  )
  private val winnerPrefix = Pattern.compile("""^([A-Z]{2}_|Fa\.\s+|Wykonawca\s+|Société\s+)""")

  private def tidy(winner: String): String =
    winnerPrefix.matcher(winner.trim).replaceFirst("").replaceAll("\\s+", " ").trim

  private def spellingKey(winner: String): String =
    legalForm.matcher(tidy(winner)).replaceAll(" ").toLowerCase.filter(_.isLetterOrDigit)

  // ── Row selection ───────────────────────────────────────────────────────────

  private val AwardNotice        = "Contract Award Notice"
  private val VeatNotice = "Voluntary Ex Ante Transparency Notice"

  // Column positions in the TedNotice.csv schema (see the *Services headers).
  private object Col:
    val NoticeId = 1; val NoticeType = 2; val PublicationDate = 3
    val CaName = 5; val CaCountry = 7
    val Title = 10; val ShortDescription = 11; val Cpv = 12
    val ProcedureType = 15
    val LotNumber = 18; val AwardTitle = 20; val LotDescription = 21; val LotCpv = 22
    val AwardDate = 23; val Value = 24; val Currency = 25
    val Offers = 28; val Winner = 29; val WinnerCountry = 31
    val ProcedureId = 34; val Category = 35

  private type Fields = Vector[String]
  extension (f: Fields) private def col(i: Int): String = f.lift(i).getOrElse("").trim

  /** `LOT-0001`, `0001` and `1` are the same lot; an empty key means "no lot number given". */
  private def lotKey(f: Fields): String =
    f.col(Col.LotNumber).toUpperCase.stripPrefix("LOT-").dropWhile(_ == '0')

  private def value(f: Fields): Option[BigDecimal] =
    scala.util.Try(BigDecimal(f.col(Col.Value))).toOption

  /** One awarded lot: the rows of the notice that was kept for it, and the award rows of the
    * same lot in the other notices of the procedure.
    */
  private final case class Award(rows: Vector[Fields], others: Vector[Fields])

  /** The awards of one procedure. Award notices come before transparency notices, the latest
    * first; a lot already taken from a notice is not taken again from the ones after it.
    */
  private def awardsOfProcedure(rows: Vector[Fields]): Vector[Award] =
    val notices = rows
      .groupBy(_.col(Col.NoticeId))
      .values
      .toVector
      .sortBy { n =>
        val f = n.head
        (f.col(Col.NoticeType) != AwardNotice, f.col(Col.PublicationDate), f.col(Col.NoticeId))
      }(using Ordering.Tuple3(Ordering.Boolean, Ordering.String.reverse, Ordering.String.reverse))
    val taken = scala.collection.mutable.LinkedHashMap.empty[String, Award]
    var wholeProcedureTaken = false
    notices.foreach { notice =>
      val lots = notice.groupBy(lotKey)
      notice.map(lotKey).distinct.foreach { key =>
        val lotRows = lots(key)
        if taken.contains(key) then taken(key) = taken(key).copy(others = taken(key).others ++ lotRows)
        else if wholeProcedureTaken || (key.isEmpty && taken.nonEmpty) then
          // The same contract again, numbered differently. It can only be attached to an award
          // when the procedure has a single one.
          if taken.sizeIs == 1 then
            val (only, award) = taken.head
            taken(only) = award.copy(others = award.others ++ lotRows)
        else
          taken(key) = Award(lotRows, Vector.empty)
          if key.isEmpty then wholeProcedureTaken = true
      }
    }
    taken.values.toVector

  // ── Flags ───────────────────────────────────────────────────────────────────

  private def re(pattern: String): Pattern =
    Pattern.compile(
      pattern,
      Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE | Pattern.UNICODE_CHARACTER_CLASS
    )

  private val framework = re(
    """framework|rahmenvereinbarung|rahmenvertrag|accord[- ]cadre|acord[- ]cadru|umow[aąy] ramow""" +
      """|accordo quadro|acuerdo marco|raamovereenkomst|rámcov|ramavtal|rammeaftale|puitesopimus|okvirni"""
  )
  private val upgradeOrService = re(
    """upgrade|nachrüst|aufrüst|wartung|instandhalt|maintenance|entretien|réparation|repair|reparatur""" +
      """|serwis|przegląd|servis|manutenzione|mantenimiento|onderhoud|mise à niveau|aggiornamento""" +
      """|actualización|modernis|moderniz"""
  )
  private val noAward = re("""^(no award|keine auftragsvergabe|non attribué)""")

  private def escape(s: String): String =
    if s.exists(c => c == ',' || c == '"' || c == '\n' || c == '\r') then
      "\"" + s.replace("\"", "\"\"") + "\""
    else s

  private def plain(n: BigDecimal): String = n.bigDecimal.toPlainString

  /** `lines` are the finished data rows of `TedNotice.csv` (no header). Returns the data rows of
    * `TedAwards.csv` (no header either — see [[header]]), oldest publication first.
    */
  def build(lines: Seq[String], aliases: VendorAliases, rates: Rates): Seq[String] =
    val awardRows = lines.toVector
      .map(ProcedureLinker.fields)
      .filter { f =>
        f.sizeIs > Col.Category &&
        (f.col(Col.NoticeType) == AwardNotice || f.col(Col.NoticeType) == VeatNotice)
      }
    val kept: Vector[(Fields, Award)] = awardRows
      .groupBy(_.col(Col.ProcedureId))
      .values
      .toVector
      .flatMap(awardsOfProcedure)
      .flatMap(award => award.rows.filter(f => categories(f.col(Col.Category))).map(_ -> award))
      .sortBy((f, _) => (f.col(Col.PublicationDate), f.col(Col.NoticeId)))

    // A winner no alias applies to is reported under its most frequent spelling.
    val spellings: Map[String, String] = kept
      .map((f, _) => f.col(Col.Winner))
      .filter(_.nonEmpty)
      .groupBy(spellingKey)
      .view
      .mapValues(_.map(tidy).groupBy(identity).toVector.sortBy((name, all) => (-all.size, name)).head._1)
      .toMap
    def vendorOf(winner: String): String =
      if winner.isEmpty || noAward.matcher(winner).find() then ""
      else aliases.vendor(winner).getOrElse(spellings.getOrElse(spellingKey(winner), tidy(winner)))

    val rows = kept.map { (f, award) =>
      val publicationYear = f.col(Col.PublicationDate).take(4).toIntOption
      val awardYear = f.col(Col.AwardDate).take(4).toIntOption
        .filter(y => y >= 2000 && publicationYear.forall(y <= _))
        .orElse(publicationYear)
      val winner = f.col(Col.Winner)
      val hasWinner = winner.nonEmpty && !noAward.matcher(winner).find()
      val vendor = vendorOf(winner)
      val amount = value(f)
      val real = amount.filter(_ > placeholderLimit)
      val currency = f.col(Col.Currency).toUpperCase
      val valueEur = for
        v <- real
        year <- awardYear
        eur <- rates.toEur(v, currency, year)
      yield eur

      val text = List(Col.Title, Col.ShortDescription, Col.AwardTitle, Col.LotDescription)
        .map(f.col)
        .mkString(" ")
      val lotCpv = if f.col(Col.LotCpv).nonEmpty then f.col(Col.LotCpv) else f.col(Col.Cpv)
      val flags = List(
        Option.when(amount.isEmpty)(ValueMissing),
        Option.when(amount.nonEmpty && real.isEmpty)(PlaceholderValue),
        Option.when(real.nonEmpty && valueEur.isEmpty)(NoRate),
        Option.when(framework.matcher(text).find())(Framework),
        Option.when(upgradeOrService.matcher(text).find() || lotCpv.startsWith("50"))(UpgradeOrService),
        Option.when(winner.contains("; "))(SeveralWinners),
        Option.when(!hasWinner)(NoWinner),
        Option.when(f.col(Col.NoticeType) == VeatNotice)(TransparencyNotice)
      ).flatten

      val otherNotices = (award.rows ++ award.others)
        .map(_.col(Col.NoticeId))
        .distinct
        .filterNot(_ == f.col(Col.NoticeId))

      // Same buyer, vendor and value: possibly the same contract (see possible_duplicate).
      val sameContract =
        for v <- real if vendor.nonEmpty
        yield (f.col(Col.CaName).toLowerCase.filter(_.isLetterOrDigit), vendor, v, currency)

      def cells(allFlags: List[String]): List[String] = List(
        f.col(Col.ProcedureId), f.col(Col.LotNumber), f.col(Col.Category),
        awardYear.fold("")(_.toString), f.col(Col.AwardDate), f.col(Col.PublicationDate),
        f.col(Col.CaName), f.col(Col.CaCountry),
        f.col(Col.Title), f.col(Col.AwardTitle), lotCpv,
        vendor, winner, f.col(Col.WinnerCountry),
        f.col(Col.Offers), f.col(Col.ProcedureType),
        if amount.isEmpty then "" else f.col(Col.Value), if amount.isEmpty then "" else currency,
        valueEur.fold("")(plain), allFlags.mkString("; "),
        f.col(Col.NoticeId), f.col(Col.NoticeType), otherNotices.mkString("; ")
      )
      (sameContract, flags, cells)
    }

    // Rows are oldest first: every row of a group but the last one is the possible duplicate.
    val latestOfGroup: Map[Any, Int] =
      rows.zipWithIndex.collect { case ((Some(key), _, _), i) => key -> i }.toMap
    rows.zipWithIndex.map { case ((sameContract, flags, cells), i) =>
      val duplicate = sameContract.exists(key => latestOfGroup(key) != i)
      val allFlags = if duplicate then flags :+ PossibleDuplicate else flags
      cells(allFlags).map(escape).mkString(",")
    }
