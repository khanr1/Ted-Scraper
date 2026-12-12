package io.github.khanr1.tedscraper
package services.eforms

import fs2.Stream

import io.github.khanr1.tedscraper.eforms.*
import io.github.khanr1.tedscraper.repositories.eforms.EFormsNoticeRepository

trait EFormsNoticeService[F[_]]:
  def getAll: Stream[F, NoticeForm]
  def getBySubtype(subtype: NoticeSubtypeCode): Stream[F, NoticeForm]
  def getContractAwards: Stream[F, CanNotice]
  def getPriorInformation: Stream[F, PinNotice]
  def getContractNotices: Stream[F, CnNotice]
  /** Header, then the data rows. */
  def toCSV(notices: Stream[F, NoticeForm]): Stream[F, String]
  /** Data rows only — for linking across formats (TedNoticeService). */
  def rows(notices: Stream[F, NoticeForm]): Stream[F, String]

object EFormsNoticeService:

  def make[F[_]](repo: EFormsNoticeRepository[F]): EFormsNoticeService[F] =
    new EFormsNoticeService[F]:
      def getAll = repo.getAll

      def getBySubtype(s: NoticeSubtypeCode): Stream[F, NoticeForm] =
        repo.getAll.filter(_.data.metadata.noticeTypeCode == s)

      def getContractAwards: Stream[F, CanNotice] =
        repo.getAll.collect { case n: CanNotice => n }

      def getPriorInformation: Stream[F, PinNotice] =
        repo.getAll.collect { case n: PinNotice => n }

      def getContractNotices: Stream[F, CnNotice] =
        repo.getAll.collect { case n: CnNotice => n }

      def toCSV(notices: Stream[F, NoticeForm]): Stream[F, String] =
        Stream.emit(EFormsNoticeService.csvHeader) ++ rows(notices).through(io.github.khanr1.tedscraper.services.ProcedureLinker.pipe)
          .through(io.github.khanr1.tedscraper.services.MarketCategory.pipe)
      def rows(notices: Stream[F, NoticeForm]): Stream[F, String] =
        notices.flatMap(n => Stream.emits(EFormsNoticeService.noticeToRows(n)))

  // ── CSV infrastructure — identical 35-column schema as r208Services / r209Services ──

  private[eforms] val csvHeader: String = List(
    "schema_version",
    "notice_oj_id", "notice_type", "publication_date", "dispatch_date",
    "ca_name", "ca_town", "ca_country", "authority_type",
    "contract_type", "contract_title", "short_description",
    "cpv_code", "cpv_additional", "nuts_code",
    "procedure_type", "award_criteria_summary", "procedure_justification",
    "lot_number", "award_contract_number", "award_contract_title",
    "lot_description", "lot_cpv",
    "award_date", "total_final_value", "total_final_currency",
    "estimated_value", "estimated_currency",
    "offers_received",
    "winner_name", "winner_town", "winner_country",
    "ref_notice_number", "relates_to_eu_project",
    "procedure_id",
    // Appended to every row by services.MarketCategory — not a Row field.
    "category"
  ).mkString(",")

  private def escape(s: String): String =
    if s.exists(c => c == ',' || c == '"' || c == '\n' || c == '\r') then
      "\"" + s.replace("\"", "\"\"") + "\""
    else s

  // productIterator renders in declaration order, must match csvHeader
  private case class Row(
    schemaVersion: String = "",
    noticeOjId: String = "", noticeType: String = "",
    publicationDate: String = "", dispatchDate: String = "",
    caName: String = "", caTown: String = "", caCountry: String = "",
    authorityType: String = "",
    contractType: String = "", contractTitle: String = "",
    shortDescription: String = "",
    cpvCode: String = "", cpvAdditional: String = "", nutsCode: String = "",
    procedureType: String = "", awardCriteriaSummary: String = "",
    procJustification: String = "",
    lotNumber: String = "", awardContractNumber: String = "",
    awardContractTitle: String = "",
    lotDescription: String = "", lotCpv: String = "",
    awardDate: String = "",
    totalFinalValue: String = "", totalFinalCurrency: String = "",
    estimatedValue: String = "", estimatedCurrency: String = "",
    offersReceived: String = "",
    winnerName: String = "", winnerTown: String = "", winnerCountry: String = "",
    refNoticeNumber: String = "", relatesToEuProject: String = "",
    // Last column. Left empty by the legacy formats (they have no procedure identifier) and
    // resolved from ref_notice_number by ProcedureLinker; eForms sets BT-04 itself.
    procedureId: String = ""
  ):
    def toCsvLine: String =
      productIterator.map(_.asInstanceOf[String]).map(escape).mkString(",")

  // ── Field helpers ────────────────────────────────────────────────────────────

  // ISO 3166-1 alpha-3 → alpha-2 for ca_country / winner_country
  private val alpha3to2: Map[String, String] = Map(
    "AUT" -> "AT", "BEL" -> "BE", "BGR" -> "BG", "HRV" -> "HR",
    "CYP" -> "CY", "CZE" -> "CZ", "DNK" -> "DK", "EST" -> "EE",
    "FIN" -> "FI", "FRA" -> "FR", "DEU" -> "DE", "GRC" -> "GR",
    "HUN" -> "HU", "IRL" -> "IE", "ITA" -> "IT", "LVA" -> "LV",
    "LTU" -> "LT", "LUX" -> "LU", "MLT" -> "MT", "NLD" -> "NL",
    "POL" -> "PL", "PRT" -> "PT", "ROU" -> "RO", "SVK" -> "SK",
    "SVN" -> "SI", "ESP" -> "ES", "SWE" -> "SE",
    // United Kingdom: TED's own code is "UK" (what the legacy R2.0.8/R2.0.9 notices carry), not
    // ISO "GB" — emit the same code for every format so the country columns are consistent.
    "GBR" -> "UK", "NOR" -> "NO", "CHE" -> "CH", "ISL" -> "IS",
    "LIE" -> "LI", "TUR" -> "TR", "MKD" -> "MK", "SRB" -> "RS",
    "ALB" -> "AL", "BIH" -> "BA", "MNE" -> "ME", "XKX" -> "XK",
    "UKR" -> "UA", "GEO" -> "GE", "ARM" -> "AM", "AZE" -> "AZ",
    "BLR" -> "BY", "MDA" -> "MD", "RUS" -> "RU", "TUN" -> "TN",
    "MAR" -> "MA", "EGY" -> "EG", "ISR" -> "IL", "JOR" -> "JO",
    "USA" -> "US", "CAN" -> "CA", "JPN" -> "JP", "CHN" -> "CN",
    "AUS" -> "AU", "BRA" -> "BR", "IND" -> "IN", "KOR" -> "KR"
  )
  private[services] def toAlpha2(s: String): String = alpha3to2.getOrElse(s, s)

  // Format Amount as integer when the fractional part is zero (321000.0 → 321000)
  private def fmtAmount(a: Amount): String =
    val d = a.value
    if d == d.toLong then d.toLong.toString else d.toString

  // Normalize a date string to YYYY-MM-DD: yyyymmdd -> ISO, or strip a trailing
  // time/timezone suffix off an already-ISO string (e.g. "2024-10-04+00:00" -> "2024-10-04").
  private def isoDatePart(s: String): String =
    if s.matches("""\d{8}""") then s"${s.take(4)}-${s.slice(4, 6)}-${s.slice(6, 8)}"
    else if s.length >= 10 && s.charAt(4) == '-' && s.charAt(7) == '-' then s.take(10)
    else s

  // Policy: when a field repeats once per language (LocalizedText), prefer English;
  // otherwise keep whichever language appears first in the source XML.
  private def preferred(lt: LocalizedText): Option[PlainText] =
    lt.values.find(_._1 == "ENG").orElse(lt.values.headOption).map(_._2)

  // Build the OJ reference string from GazetteID ("NNN/YYYY") + NoticePublicationID ("NNNNNNNN-YYYY").
  // Produces "YYYY/S NNN-NNNNNN" matching the traditional TED format; falls back to NoticePublicationID alone.
  private def ojRef(meta: NoticeMetadata): String =
    (meta.gazetteId, meta.noticePublicationId) match
      case (Some(gaz), Some(pubId)) =>
        // GazetteID = "NNN/YYYY", NoticePublicationID = "NNNNNNNN-YYYY"
        val gazetteStr = gaz.value                      // e.g. "10/2025"
        val pubStr     = pubId.value                    // e.g. "00028660-2025"
        gazetteStr.split('/') match
          case Array(issue, year) =>
            // Strip leading zeros from the doc number (drop the trailing -YYYY)
            val docNum = pubStr.split('-').headOption.getOrElse(pubStr).replaceFirst("^0+", "")
            s"$year/S $issue-$docNum"
          case _ => pubStr
      case (None, Some(pubId)) => pubId.value
      case _                   => meta.noticeId.value   // last resort: UUID

  // BT-105 procurement-procedure-type codelist → human-readable label (mirrors r208/r209 style)
  private def procedureTypeLabel(code: Option[PlainText]): String = code.map(_.value) match
    case Some("open")         => "Open"
    case Some("restricted")   => "Restricted"
    case Some("neg-wo-call")  => "Negotiated without Call"
    case Some("neg-w-call")   => "Negotiated with Call"
    case Some("comp-dial")    => "Competitive Dialogue"
    case Some("comp-tend")    => "Competitive Tendering"
    case Some("innovation")   => "Innovation Partnership"
    case Some("oth-mult")     => "Other (Multiple)"
    case Some(other)          => other
    case None                 => ""

  private val criterionTypeLabel = Map("price" -> "Price", "cost" -> "Cost", "quality" -> "Quality")

  // Same shape as the legacy formats: "Lowest price" when price is the only criterion, else
  // "MEAT: <name> <weight>; …". The weight unit follows BT-5421 (per-* = percentage,
  // poi-* = points, ord-imp = order of importance, dec-* = plain decimal).
  private def awardCriteriaStr(criteria: List[LotAwardCriterion]): String =
    val types = criteria.flatMap(_.criterionType.map(_.value))
    if criteria.isEmpty then ""
    else if types.nonEmpty && types.forall(_ == "price") && criteria.sizeIs == 1 then "Lowest price"
    else
      "MEAT: " + criteria.map { c =>
        val typeLabel = c.criterionType.map(_.value).map(t => criterionTypeLabel.getOrElse(t, t))
        val label = preferred(c.name).map(_.value)
          .orElse(typeLabel)
          .orElse(preferred(c.description).map(_.value))
          .getOrElse("")
        val weight = c.weight.map(_.value).fold("") { w =>
          c.weightType.map(_.value) match
            case Some(t) if t.startsWith("per-") => s" $w%"
            case Some(t) if t.startsWith("poi-") => s" $w points"
            case Some("ord-imp")                 => s" (order $w)"
            case _                               => s" $w"
        }
        s"$label$weight"
      }.mkString("; ")

  private def euFundedStr(flags: List[Boolean]): String =
    if flags.isEmpty then "" else flags.contains(true).toString

  private def noticeTypeLabel(nf: NoticeForm): String = nf match
    case _: PinNotice =>
      nf.noticeSubtype.value match
        case s if s.startsWith("pin-buyer")       => "Prior Information Notice (Buyer Profile)"
        case s if s.startsWith("pin-rtl")         => "Prior Information Notice (Reduced Time Limit)"
        case s if s.startsWith("pin-cfc-social")  => "Prior Information Notice (CfC Social)"
        case s if s.startsWith("pin-cfc")         => "Prior Information Notice (CfC)"
        case _                                     => "Prior Information Notice"
    case _: CnNotice =>
      nf.noticeSubtype.value match
        case s if s.startsWith("cn-social") => "Contract Notice (Social Services)"
        case s if s.startsWith("cn-desg")   => "Design Contest Notice"
        case _                               => "Contract Notice"
    case _: CanNotice =>
      nf.noticeSubtype.value match
        case "veat"                              => "Voluntary Ex Ante Transparency Notice"
        case s if s.startsWith("can-social")    => "Contract Award Notice (Social Services)"
        case s if s.startsWith("can-desg")      => "Contract Award Notice (Design Contest)"
        case s if s.startsWith("can-modif")     => "Contract Award Notice (Modification)"
        case _                                   => "Contract Award Notice"
    case _: UnknownNotice => nf.noticeSubtype.value

  // ── Row builder ──────────────────────────────────────────────────────────────

  private[eforms] def noticeToRows(nf: NoticeForm): List[String] =
    val n    = nf.data
    val meta = n.metadata

    // Organisation lookup map: orgId → Organization
    val orgMap = n.organizations.map(o => o.company.organizationId -> o).toMap

    // Buyer: first buyer → look up org
    val firstBuyer = n.buyers.headOption
    val buyerOrg   = firstBuyer.flatMap(b => orgMap.get(b.organizationRef))
    val caName     = buyerOrg.flatMap(o => preferred(o.company.name)).map(_.value).getOrElse("")
    val caTown     = buyerOrg.flatMap(_.company.address).flatMap(_.city).map(_.value).getOrElse("")
    val caCountry  = toAlpha2(buyerOrg.flatMap(_.company.address).flatMap(_.country).map(_.value).getOrElse(""))
    val authType   = firstBuyer.flatMap(_.legalType).map(_.label).getOrElse("")

    // Procedure-level scope (ND-ProcedureProcurementScope)
    val procScope = n.procedureScope

    // Procedure-level fields (fall back to first lot's scope if absent)
    val procContractType = procScope.flatMap(_.contractNature)
                             .orElse(n.lots.headOption.flatMap(_.scope.contractNature))
                             .map(_.toString).getOrElse("")
    val procTitle        = procScope.flatMap(s => preferred(s.lotTitle))
                             .orElse(n.lots.headOption.flatMap(l => preferred(l.scope.lotTitle)))
                             .map(_.value).getOrElse("")
    val procDesc         = procScope.flatMap(s => preferred(s.lotDescription))
                             .orElse(n.lots.headOption.flatMap(l => preferred(l.scope.lotDescription)))
                             .map(_.value).getOrElse("")
    val procCpv          = procScope.flatMap(_.mainCpvCode).map(_.value)
                             .orElse(n.lots.headOption.flatMap(_.scope.mainCpvCode).map(_.value))
                             .getOrElse("")

    // Estimated value: procedure scope first, fall back to first lot
    val procEstValue    = procScope.flatMap(_.estimatedValue)
                           .orElse(n.lots.headOption.flatMap(_.scope.estimatedValue))
    val procEstCurrency = procScope.flatMap(_.estimatedCurrency)
                           .orElse(n.lots.headOption.flatMap(_.scope.estimatedCurrency))

    // Lot-level columns of one row. The estimate is the lot's own (BT-27-Lot), falling back to
    // the procedure-level one — never another lot's.
    def withLot(row: Row, lot: Lot): Row =
      val scope = lot.scope
      val terms = lot.terms
      val est   = scope.estimatedValue.map(v => (fmtAmount(v), scope.estimatedCurrency.map(_.value).getOrElse("")))
                    .orElse(procScope.flatMap(s => s.estimatedValue.map(v =>
                      (fmtAmount(v), s.estimatedCurrency.map(_.value).getOrElse("")))))
      row.copy(
        lotNumber            = lot.lotId.value,
        awardContractTitle   = preferred(scope.lotTitle).map(_.value).getOrElse(""),
        lotDescription       = preferred(scope.lotDescription).map(_.value).getOrElse(""),
        lotCpv               = scope.mainCpvCode.map(_.value).getOrElse(""),
        nutsCode             = scope.nutsCode.map(_.value).mkString(";"),
        awardCriteriaSummary = terms.fold("")(t => awardCriteriaStr(t.awardCriteria)),
        relatesToEuProject   = euFundedStr(terms.flatMap(_.euFunded).toList),
        estimatedValue       = est.fold("")(_._1),
        estimatedCurrency    = est.fold("")(_._2)
      )

    // Notice-level base row
    val baseRow = Row(
      schemaVersion  = meta.sdkVersion.value,
      noticeOjId     = ojRef(meta),
      noticeType     = noticeTypeLabel(nf),
      publicationDate= meta.publicationDate.map(_.value).map(isoDatePart).getOrElse(""),
      dispatchDate   = meta.issueDate.map(_.value).map(isoDatePart).getOrElse(""),
      caName         = caName,
      caTown         = caTown,
      caCountry      = caCountry,
      authorityType  = authType,
      contractType   = procContractType,
      contractTitle  = procTitle,
      shortDescription = procDesc,
      cpvCode        = procCpv,
      cpvAdditional  = procScope.fold(Nil)(_.additionalCpvCodes).map(_.value).mkString(";"), // BT-263
      procedureType  = procedureTypeLabel(n.procedureCode),
      // BT-539: per lot; on a row that is not tied to a lot, only when the notice has one lot
      awardCriteriaSummary = n.lots match
        case single :: Nil => single.terms.fold("")(t => awardCriteriaStr(t.awardCriteria))
        case _             => "",
      procJustification    = n.procedureJustification.map(_.value).getOrElse(""),
      estimatedValue       = procEstValue.map(fmtAmount).getOrElse(""),
      estimatedCurrency    = procEstCurrency.map(_.value).getOrElse(""),
      refNoticeNumber      = n.previousNotice.map(_.value).getOrElse(""),
      procedureId          = meta.contractFolderId.map(_.value).getOrElse(""), // BT-04
      relatesToEuProject   = euFundedStr(n.lots.flatMap(_.terms).flatMap(_.euFunded)) // BT-60, any lot
    )

    // Index maps for result section lookups
    val lotMap      = n.lots.map(l => l.lotId -> l).toMap
    val noticeResult= n.noticeResult

    noticeResult match
      case None =>
        // PIN or CN: no award columns. One row per lot (like the legacy contract notices), or a
        // single envelope row when the notice declares no lot.
        if n.lots.isEmpty then List(baseRow.toCsvLine)
        else n.lots.map(lot => withLot(baseRow, lot).toCsvLine)

      case Some(nr) if nr.lotResults.isEmpty =>
        // CAN with no lot results: one row with notice totals
        List(baseRow.copy(
          totalFinalValue   = nr.totalAmount.map(fmtAmount).getOrElse(""),
          totalFinalCurrency= nr.currency.map(_.value).getOrElse("")
        ).toCsvLine)

      case Some(nr) =>
        val tenderMap   = nr.tenders.map(t => t.tenderId -> t).toMap
        val contractMap = nr.settledContracts.map(c => c.contractId -> c).toMap
        val tpMap       = nr.tenderingParties.map(tp => tp.tenderingPartyId -> tp).toMap

        nr.lotResults.map { lr =>
          val lot      = lr.lotRef.flatMap(lotMap.get)
          val scope    = lot.map(_.scope)
          val contract = lr.contractRef.flatMap(contractMap.get)
          val tender   = contract.flatMap(_.tenderRef).flatMap(tenderMap.get)
          val tp       = tender.flatMap(_.tenderingPartyRef).flatMap(tpMap.get)
          val winOrg   = tp.flatMap(_.tendererOrgRefs.headOption).flatMap(orgMap.get)

          // Winner info: prefer TenderingParty.name, fall back to winner org
          val wName    = tp.flatMap(t => preferred(t.name))
                           .orElse(winOrg.flatMap(o => preferred(o.company.name))).map(_.value).getOrElse("")
          val wTown    = winOrg.flatMap(_.company.address).flatMap(_.city).map(_.value).getOrElse("")
          val wCountry = toAlpha2(winOrg.flatMap(_.company.address).flatMap(_.country).map(_.value).getOrElse(""))

          // BT-161 (notice total) stands in for a missing tender amount only when the notice has
          // a single lot result: repeated on several rows it would multiply the total.
          val singleResult = nr.lotResults.sizeIs == 1
          val ownAmount    = tender.flatMap(_.payableAmount)
          val useNotice    = ownAmount.isEmpty && singleResult

          lot.fold(baseRow)(withLot(baseRow, _)).copy(
            lotNumber          = lr.lotRef.map(_.value).getOrElse(""),
            awardContractNumber= contract.flatMap(_.contractReference).map(_.value).getOrElse(""),
            awardContractTitle = scope.flatMap(s => preferred(s.lotTitle))
                                   .orElse(contract.flatMap(c => preferred(c.title))).map(_.value).getOrElse(""),
            // BT-145 contract conclusion date (what the legacy formats export), else BT-1451
            // winner decision date.
            awardDate          = contract.flatMap(c => c.issueDate.orElse(c.awardDate))
                                   .map(_.value).map(isoDatePart).getOrElse(""),
            totalFinalValue    = ownAmount.map(fmtAmount)
                                   .orElse(if useNotice then nr.totalAmount.map(fmtAmount) else None).getOrElse(""),
            totalFinalCurrency = if ownAmount.isDefined then tender.flatMap(_.currency).map(_.value).getOrElse("")
                                 else if useNotice then nr.currency.map(_.value).getOrElse("")
                                 else "",
            offersReceived     = lr.offersReceived.fold("")(_.toString),
            winnerName         = wName,
            winnerTown         = wTown,
            winnerCountry      = wCountry
          ).toCsvLine
        }
