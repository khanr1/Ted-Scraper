package io.github.khanr1.tedscraper
package services

import java.util.regex.Pattern

import fs2.Stream

/** Appends the last CSV column, `category`: what the row is about, from the point of view of the
  * research-cryostat market. It only adds a label — no row is dropped and no other cell changes —
  * so the CSV can be filtered on it.
  *
  *   - `dilution`             a dilution refrigerator or another sub-kelvin system (He-3, ADR)
  *   - `research_cryostat`    a cryostat in a physics context (helium, magnet, optics, vacuum, …)
  *   - `cryostat_unclear`     a cryostat, with nothing saying which kind
  *   - `medical_cryostat`     a histology cryostat (microtome) or its consumables and servicing
  *   - `cryo_vendor`          no cryostat named, but a specialist cryogenics maker is
  *   - `other_vendor_product` no cryostat named; a maker that also sells other equipment is
  *                            (Oxford Instruments, Quantum Design, attocube)
  *   - `other`                none of the above
  *
  * The label is a keyword match on the text of the row, in the languages TED notices are written
  * in — a filter to narrow the rows down, not a verified classification. The text is the row's own
  * lot text (`award_contract_title`, `lot_description`); the notice-level text is added only for a
  * notice with a single row, because one cryostat lot among the hundreds of a laboratory framework
  * must not label the other lots. When no lot of a notice names a cryostat but its title does
  * ("two dilution refrigerators", lots "Lot 1" and "Lot 2"), the title is added.
  *
  * Like [[ProcedureLinker]], this needs every row of a notice at once, so the rows are buffered.
  */
object MarketCategory:

  val Dilution           = "dilution"
  val ResearchCryostat   = "research_cryostat"
  val CryostatUnclear    = "cryostat_unclear"
  val MedicalCryostat    = "medical_cryostat"
  val CryoVendor         = "cryo_vendor"
  val OtherVendorProduct = "other_vendor_product"
  val Other              = "other"

  // Column positions in the shared CSV schema (see the *Services headers).
  private val NoticeIdCol = 1
  private val CaNameCol = 5
  private val TitleCol = 10
  private val ShortDescriptionCol = 11
  private val CpvCol = 12
  private val JustificationCol = 17
  private val AwardTitleCol = 20
  private val LotDescriptionCol = 21
  private val LotCpvCol = 22
  private val WinnerCol = 29

  private def re(pattern: String): Pattern =
    Pattern.compile(
      pattern,
      Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE | Pattern.UNICODE_CHARACTER_CLASS
    )
  extension (p: Pattern) private def in(s: String): Boolean = p.matcher(s).find()

  // Dilution refrigerators and other sub-kelvin systems.
  private val dilution = re(
    """dilution|diluci[oóò]|diluizione|diluição|dilucijsk|verdünnungs|verdunnings|entmischung""" +
      """|misch(ungs)?-?kryostat|atšķaidīšan|rozcieńcz|ředicí|rozpouštěcí|laimennus|utspädning|fortynding""" +
      """|m ?kelvin|milli[- ]?kelvin|atskiest|sub[- ]?kelvin|sub[- ]k\b|\bmk\b|3he\b|he-?3\b|helium-3|hélium 3""" +
      """|adiabatic demag|\badr\b"""
  )
  // "Dilution" in the laboratory-reagent sense.
  // … and a "millikelvin thermometer" is a precise thermometer, not a sub-kelvin one.
  private val notDilution = re(
    """microdilu|mikrodilu|tampon|anticorp|antibio|antikörper|millikelvin[- ]thermomet"""
  )
  private val cold = re("""refrig|réfrig|kühl|[ck]r[yi]o|fridge|kelvin""")
  private val cryostat = re(
    """[ck]r[yi][oò]st|kryosystem|cryo-?system|kriosztát|pulse[- ]tube|cryocooler""" +
      """|kryokühler|closed[- ]cycle"""
  )
  // Cryogenic systems described without the word cryostat. These wordings also turn up in the
  // long description of unrelated equipment, so they only count in a title.
  private val cryogenicSystem = re(
    """sistema criog[eéè]nic|sistema de criogenia|syst[eè]me cryog[eé]nique|cryogenic (measurement )?system""" +
      """|cryogen(ic)?s?[- ]?free|cryo[- ]?free|kryogenfrei|tubo de pulso|tubo pulsato|crioenfri|criorefriger""" +
      """|[ck]r[yi]o[- ]?magn|cryogenic probe|puntas criog""" +
      """|\bppms\b|physical propert(y|ies) measurement|dynacool"""
  )
  // Histology: microtomes, tissue, pathology, blades, embedding media, the usual makes.
  private val medical = re(
    """mi[ck]rotom|histol|histop|histoch|patol[oò]g|patholog|teixit|anatom|criotom|cryotom|kryotom|cryosect""" +
      """|frozen section|sectioning|secțion|sectionare|gefrierschnitt|schnellschnitt|tissue|țesut|tesut""" +
      """|tessut|gewebe|biops|parafin|paraffin|morfopat|krio[ck]omor|cryoabl|crioabl|kryoabl|dermat""" +
      """|chirurg|surger|surgic|coloran|stain(?!less)|slide|autops|necrops|laborator clinic|spital""" +
      """|hospital|klinik|szpital|nemocnic|shandon|cryocut|leica|\bmicrom\b|wolnostoj|półautomat""" +
      """|noż[ea]|ostrz|sasaldēt|blade|klinge|cuchill|griešan|taglio|schnittdick|snij|krojen|skrawa""" +
      """|embedding|einbett|inclusione""" +
      // Histology cryostats named by their model only.
      """|\bCM ?(1\d{3}|3050)|cryostar|\bHM ?5\d\d|tissue[- ]?tek|\bNX ?[57]0\b""" +
      // Cryogen-free medical imaging.
      """|\bMRI\b|\bPET[/-]|magnetic resonance (imaging|scanner)|risonanza magnetica per imaging""" +
      """|kernspintomogra|ganzkörper"""
  )
  private val medicalBuyer = re(
    """szpital|spital|hospital|hôpital|hopital|ospedal|krankenhaus|klinik|clinic|kórház|nemocnic""" +
      """|onkolog|oncolog|zdrow|medyczn|medical|médic|medizin|sanita|sanitar|\bCHU\b|\bASL\b|\bAOU\b""" +
      """|\bNHS\b|sairaala|sjukhus|ziekenhuis|bolnic|ligonin|slimnīc|veterin|weteryn"""
  )
  private val medicalWinner = re(
    """leica|kawa\.?ska|medist|elektro ?med|tunic|thermo fisher|epredia|sakura|histolab|bio-?optica""" +
      """|diapath|\bmicrom\b"""
  )
  private val physics = re(
    """heli|\bhe\b|magnet|tesla|\d ?T\b|optic|optik|optisch|optiq|optycz|óptic|ottic|closed[- ]c""" +
      """|circuit ferm|ciclo c|geschloss|uzavřen|zamkni|vacu|vaku|vide\b|supra|super[ck]ond|quant|kwant""" +
      """|spe[ck]tr|laser|\d ?K\b|kelvin|ppms|squid|physi|fizy|fyzi|fisic|físic|nano|mössbauer|mossbauer""" +
      """|neutron|synchrotron|detector|detektor|kryogen|cryogen|criogen|kriogen|low[- ]temp|tieftemp""" +
      """|basse temp|nisk|baja temp|bassa temp|pulse|puls|tube|rohr|STM|AFM|raster|scanning""" +
      """|probe ?station|max-planck|cnrs|cea\b|helmholtz|fraunhofer|infn|cern|iter|fusion|desy|xfel|fair\b"""
  )
  // Makers whose whole business is cryogenic systems.
  private val cryoVendor = re(
    """blue ?fors|bleufors|blufors|kiutra|qu?inu\b|maybell quantum|leiden cryogenics|ice ?oxford|cryoconcept""" +
      """|entropy gmbh|zero ?point cryo|cryogenic (ltd|limited)|cryovac|cryomech|montana instruments""" +
      """|(?<!and )advanced research systems|coldedge|gvl cryo|lake ?shore cryo|janis research""" +
      // American ULT Cryogenics is the company behind the Janis name.
      """|american ult cryo|cryo industries of america"""
  )
  // Makers of cryostats that also sell etchers, detectors, microscopes, …
  private val otherVendor = re("""oxford instr|quantum ?design|attocube""")

  private def namesCryostat(text: String): Boolean = dilution.in(text) || cryostat.in(text)

  private def titleNamesCryostat(title: String): Boolean =
    namesCryostat(title) || cryogenicSystem.in(title)

  private def lotText(f: Vector[String]): String =
    f.lift(AwardTitleCol).getOrElse("") + " " + f.lift(LotDescriptionCol).getOrElse("")

  /** What a category is decided on, whatever the source of the contract.
    *
    * @param text        everything the contract says about what is bought
    * @param titles      the titles within `text` (see `cryogenicSystem`)
    * @param medicalCode the contract carries a classification code for medical goods or services
    * @param reagentCode the code is one under which "dilution" means a laboratory reagent
    * @param researchBuyer the buyer is known to be a physics laboratory, whatever its name says
    */
  final case class Subject(
      text: String,
      titles: String,
      buyer: String,
      winner: String,
      medicalCode: Boolean,
      reagentCode: Boolean,
      researchBuyer: Boolean = false
  )

  /** The winner is a maker of research cryostats or of other low-temperature laboratory equipment. */
  def isResearchMaker(winner: String): Boolean = cryoVendor.in(winner) || otherVendor.in(winner)

  def classify(s: Subject): String =
    import s.*
    if dilution.in(text) && !notDilution.in(text) && (!reagentCode || cold.in(text)) then Dilution
    else if cryostat.in(text) || cryogenicSystem.in(titles) then
      // A maker of research cryostats does not win a histology or imaging contract: its cryostat
      // is a research one, whatever the code and however little the text says.
      val researchMaker = isResearchMaker(winner)
      if researchMaker then ResearchCryostat
      else if medicalCode || medical.in(text) || medicalBuyer.in(buyer + " " + text) ||
        medicalWinner.in(winner)
      then MedicalCryostat
      else if physics.in(text + " " + buyer) || researchBuyer then ResearchCryostat
      else CryostatUnclear
    else if cryoVendor.in(winner + " " + text) then CryoVendor
    else if otherVendor.in(winner + " " + text) then OtherVendorProduct
    else Other

  /** The category of one row, given the text it is judged on and the titles within that text. */
  private def categoryOf(f: Vector[String], text: String, titles: String): String =
    def col(i: Int): String = f.lift(i).getOrElse("")
    val lotCpv = if col(LotCpvCol).nonEmpty then col(LotCpvCol) else col(CpvCol)
    val medicalCpv =
      Set("33", "85")(lotCpv.take(2)) || Set("33", "85")(col(CpvCol).take(2)) ||
        Set("5040", "5041", "5042")(lotCpv.take(4))
    classify(
      Subject(
        text = text,
        titles = titles,
        buyer = col(CaNameCol),
        winner = col(WinnerCol),
        medicalCode = medicalCpv,
        reagentCode = medicalCpv || lotCpv.take(2) == "24"
      )
    )

  /** The categories of the rows of one notice, in order. */
  private def categoriesOfNotice(rows: Seq[Vector[String]]): Seq[String] =
    def col(f: Vector[String], i: Int): String = f.lift(i).getOrElse("")
    val anyLotNamesCryostat = rows.exists { f =>
      namesCryostat(lotText(f)) || cryogenicSystem.in(col(f, AwardTitleCol))
    }
    rows.map { f =>
      val lotTitle = col(f, AwardTitleCol)
      val noticeTitle = col(f, TitleCol)
      if rows.sizeIs == 1 then
        categoryOf(
          f,
          lotText(f) + " " + noticeTitle + " " + col(f, ShortDescriptionCol) + " " + col(f, JustificationCol),
          lotTitle + " " + noticeTitle
        )
      else if !anyLotNamesCryostat && titleNamesCryostat(noticeTitle) then
        categoryOf(f, lotText(f) + " " + noticeTitle, lotTitle + " " + noticeTitle)
      else categoryOf(f, lotText(f), lotTitle)
    }

  /** `lines` are complete data rows (no header). Returns them, in order, with the category
    * appended as one more field.
    */
  def tag(lines: Seq[String]): Seq[String] =
    val parsed = lines.map(ProcedureLinker.fields)
    val byNotice = parsed.zipWithIndex.groupBy((f, _) => f.lift(NoticeIdCol).getOrElse(""))
    val categories = new Array[String](lines.length)
    byNotice.values.foreach { rows =>
      categoriesOfNotice(rows.map(_._1)).zip(rows).foreach { case (category, (_, i)) =>
        categories(i) = category
      }
    }
    lines.zip(categories).map((line, category) => s"$line,$category")

  def pipe[F[_]]: fs2.Pipe[F, String, String] =
    _.fold(Vector.empty[String])(_ :+ _).flatMap(all => Stream.emits(tag(all)))
