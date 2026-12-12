package io.github.khanr1.tedscraper

import cats.effect.IO
import weaver.*

import io.github.khanr1.tedscraper.services.UsGrantsTable
import io.github.khanr1.tedscraper.services.AwardsTable.Rates
import io.github.khanr1.tedscraper.usaspending.UsGrant
import io.github.khanr1.tedscraper.usaspending.UsAwardFixtures.grant

object UsGrantsTableSuite extends SimpleIOSuite:

  private val rates = Rates.parse(List("currency,year,units_per_eur", "USD,2024,1.0824", "USD,2023,1.0813"))
  private val columns = UsGrantsTable.header.split(",").toList

  // No cell of these tests holds a quoted comma, except where the test reads the raw line.
  private def table(grants: UsGrant*): List[Map[String, String]] =
    UsGrantsTable.build(grants, rates).toList.map(line => columns.zip(line.split(",", -1)).toMap)

  private def flags(row: Map[String, String]): Set[String] =
    row("flags").split("; ").filter(_.nonEmpty).toSet

  test("a grant that buys a dilution refrigerator: who, when, how much, under which programme") {
    val row = table(grant()).head
    IO(
      expect(row("grant_id") == "G1") and expect(row("category") == "dilution") and
        expect(flags(row) == Set("equipment_grant")) and expect(row("award_year") == "2024") and
        expect(row("award_date") == "2024-06-13") and expect(row("end_date") == "2027-06-12") and
        expect(row("recipient") == "ACME UNIVERSITY") and expect(row("recipient_state") == "CA") and
        expect(row("agency") == "National Science Foundation") and
        expect(row("program") == "47.049 Mathematical and Physical Sciences") and
        expect(row("amount_usd") == "500000") and expect(row("amount_eur") == "461936.44") and
        expect(row("mention") == "MRI: ACQUISITION OF A DILUTION REFRIGERATOR")
    )
  }

  test("research that only mentions the instrument is kept, without the equipment flag") {
    val text = "CAREER: QUANTUM TRANSPORT IN TWISTED BILAYERS -" + (" THE PROJECT STUDIES CORRELATED STATES." * 20) +
      " MEASUREMENTS ARE CARRIED OUT IN A DILUTION REFRIGERATOR AT 10 MK." + (" STUDENTS ARE TRAINED." * 20)
    val lines = UsGrantsTable.build(List(grant(description = text)), rates)
    val row = columns.zip(lines.head.split(",", -1)).toMap
    IO(
      expect(row("category") == "dilution") and expect(flags(row).isEmpty) and
        // The description is cut; the passage naming the instrument is quoted with its surroundings.
        expect(row("description").endsWith(" […]")) and expect(row("description").length == 504) and
        expect(row("mention").startsWith("… ")) and expect(row("mention").endsWith(" …")) and
        expect(row("mention").contains("CARRIED OUT IN A DILUTION REFRIGERATOR AT 10 MK."))
    )
  }

  test("a cryostat is a research one under a research agency and a histology one under a medical agency") {
    val rows = table(
      grant(awardId = "ASST_NON_A_1", description = "DURIP: A CLOSED-CYCLE OPTICAL CRYOSTAT FOR SPECTROSCOPY",
        agency = "Department of Defense", program = "12.431 Basic Scientific Research"),
      grant(awardId = "ASST_NON_B_1", description = "TISSUE BANK: SECTIONS ARE CUT ON A CRYOSTAT",
        agency = "Department of Health and Human Services"),
      grant(awardId = "ASST_NON_C_1", description = "MRI: ACQUISITION OF A CRYOGEN-FREE PHYSICAL PROPERTY MEASUREMENT SYSTEM"),
      grant(awardId = "ASST_NON_D_1", description = "SBIR PHASE I: FIBER OPTIC SENSORS FOR CRYOGENIC FUEL",
        recipient = "LAKE SHORE CRYOTRONICS, INC."),
      // The cryostat of an NMR magnet is not a research cryostat.
      grant(awardId = "ASST_NON_E_1", description = "MRI: TRACK 1 ACQUISITION OF A 600MHZ NMR SPECTROMETER -THE ACQUISITION" +
        " OF THIS INSTRUMENT INCLUDES A SUPERCONDUCTING MAGNET WITH A LOW LOSS CRYOSTAT")
    )
    IO(
      expect(rows.map(r => r("grant_id") -> r("category")) == List("A" -> "research_cryostat", "C" -> "research_cryostat")) and
        expect(rows.forall(r => flags(r)("equipment_grant")))
    )
  }

  test("equipment grant: an instrumentation programme, a buying word next to the instrument, or a title that is the instrument") {
    def flagsOf(description: String, recipient: String = "ACME UNIVERSITY"): Set[String] =
      flags(table(grant(description = description, recipient = recipient)).head)
    val abstractOnly = "CAREER: SUPERCONDUCTING CIRCUITS -" + (" THE PROJECT STUDIES QUBITS." * 20) +
      " AMPLIFIERS ARE PLACED INSIDE DILUTION REFRIGERATORS."
    IO(
      expect(flagsOf("(DURIP) BOLSTERING QUANTUM SCIENCE AT MILLIKELVIN TEMPERATURES") == Set("equipment_grant")) and
        expect(flagsOf("THIS GRANT PROVIDES PARTIAL SUPPORT FOR THE PURCHASE OF A NEW DILUTION REFRIGERATOR") == Set("equipment_grant")) and
        expect(flagsOf("A CRYOGEN-FREE HELIUM DILUTION REFRIGERATOR FOR QUANTUM INFORMATION SCIENCE") == Set("equipment_grant")) and
        expect(flagsOf("NEW START GRANT - MILLIKELVIN CRYOSTAT FOR PROBING NEAR-FIELD HEAT TRANSFER") == Set("equipment_grant")) and
        // The instrument is what the research is done with, or what is being developed.
        expect(flagsOf("CAREER: PRECISION SPECTROSCOPY OF MILLIKELVIN TRAPPED MOLECULAR IONS").isEmpty) and
        expect(flagsOf("VANADIUM SUPERCONDUCTING HEAT SWITCH FOR ADIABATIC DEMAGNETIZATION REFRIGERATORS").isEmpty) and
        expect(flagsOf("DEVELOPMENT OF A SUB MILLIKELVIN DEMAGNETIZATION REFRIGERATOR").isEmpty) and
        expect(flagsOf(abstractOnly).isEmpty) and
        // Money for a supplier to develop a product is not a purchase.
        expect(flagsOf("ADVANCED DILUTION REFRIGERATOR TECHNOLOGIES FOR QIS SYSTEMS", "CREARE LLC") == Set("company_recipient")) and
        expect(flagsOf("A COLD CYCLE DILUTION REFRIGERATOR FOR MILLIKELVIN COOLING", "ADVANCED RESEARCH SYSTEMS, INC.") ==
          Set("company_recipient")) and
        // The research corporation of a university is the university.
        expect(flagsOf("A CRYOGEN-FREE DILUTION REFRIGERATOR AT CALIFORNIA STATE UNIVERSITY SAN MARCOS",
          "CALIFORNIA STATE UNIVERSITY SAN MARCOS CORPORATION") == Set("equipment_grant"))
    )
  }

  test("grants come oldest first; a grant without amount is flagged and not converted") {
    val rows = table(
      grant(awardId = "ASST_NON_LATE_1", dateSigned = "2024-09-01"),
      grant(awardId = "ASST_NON_EARLY_1", dateSigned = "2023-02-01", totalObligation = None)
    )
    IO(
      expect(rows.map(_("grant_id")) == List("EARLY", "LATE")) and
        expect(rows.head("amount_usd") == "" && rows.head("amount_eur") == "") and
        expect(flags(rows.head) == Set("equipment_grant", "value_missing"))
    )
  }

  test("an empty archive gives no row, and the header has one name per cell") {
    val line = UsGrantsTable.build(List(grant(recipient = "REGENTS OF THE UNIVERSITY OF X, THE")), rates).head
    IO(
      expect(UsGrantsTable.build(Nil, rates).isEmpty) and
        expect(line.contains(""","REGENTS OF THE UNIVERSITY OF X, THE",CA,""")) and
        expect(line.split(",", -1).length == columns.size + 1)
    )
  }
