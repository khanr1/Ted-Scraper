package io.github.khanr1.tedscraper
package usaspending

import weaver.*

object UsAwardJsonSuite extends SimpleIOSuite:

  // A real record, as served by api.usaspending.gov/api/v2/awards/<id>/.
  private val realRecord: String =
    scala.util
      .Using(
        scala.io.Source.fromResource("usaspending/CONT_AWD_1333ND24PNB680194_1341_-NONE-_-NONE-.json")(using
          scala.io.Codec.UTF8
        )
      )(_.mkString)
      .get

  pureTest("a real award record is decoded field by field") {
    val decoded = UsAwardJson.decode(realRecord)
    expect(
      decoded == Right(
        UsAward(
          awardId = "CONT_AWD_1333ND24PNB680194_1341_-NONE-_-NONE-",
          piid = "1333ND24PNB680194",
          awardType = "PURCHASE ORDER",
          description = "BLUEFORS LOW-NOISE FLEXIBLE GRAPHITE COATED SMA COAXES AND FILTERS",
          dateSigned = "2024-05-30",
          lastModified = "2024-07-16",
          totalObligation = Some(BigDecimal("60082.16")),
          baseAndAllOptions = Some(BigDecimal("60082.16")),
          agency = "Department of Commerce",
          subAgency = "National Institute of Standards and Technology",
          office = "DEPT OF COMMERCE NIST",
          recipient = "BLUEFORS INC",
          parentRecipient = "BLUEFORS INC",
          recipientCountry = "USA",
          psc = "6640",
          pscDescription = "LABORATORY EQUIPMENT AND SUPPLIES",
          naics = "334513",
          naicsDescription =
            "INSTRUMENTS AND RELATED PRODUCTS MANUFACTURING FOR MEASURING, DISPLAYING, AND CONTROLLING INDUSTRIAL PROCESS VARIABLES",
          offersReceived = "1",
          extentCompeted = "G",
          extentCompetedDescription = "NOT COMPETED UNDER SAP",
          solicitationId = "1333ND24QNB680223",
          parentPiid = ""
        )
      )
    )
  }

  pureTest("an order carries the number of its parent contract, and a numeric offers count is read") {
    val json =
      """{"generated_unique_award_id":"CONT_AWD_0001_9700_N0001420D0001_9700","piid":"0001",
        | "parent_award":{"piid":"N0001420D0001"},
        | "latest_transaction_contract_data":{"number_of_offers_received":3}}""".stripMargin
    val decoded = UsAwardJson.decode(json)
    expect(decoded.map(_.parentPiid) == Right("N0001420D0001")) and
      expect(decoded.map(_.offersReceived) == Right("3"))
  }

  pureTest("missing fields become empty, never an error; whitespace is normalised") {
    val decoded = UsAwardJson.decode(
      """{"generated_unique_award_id":"CONT_AWD_X_1_-NONE-_-NONE-","description":"  DILUTION\n  REFRIGERATOR ",
        | "total_obligation":null,"recipient":null}""".stripMargin
    )
    expect(decoded.map(_.description) == Right("DILUTION REFRIGERATOR")) and
      expect(decoded.map(_.totalObligation) == Right(None)) and
      expect(decoded.map(_.recipient) == Right(""))
  }

  pureTest("what is not an award record is refused") {
    expect(UsAwardJson.decode("""{"detail":"No Award found"}""").isLeft) and
      expect(UsAwardJson.decode("<html>busy</html>").isLeft)
  }

  // A real grant record, from the same route.
  private val realGrant: String =
    scala.util
      .Using(scala.io.Source.fromResource("usaspending/ASST_NON_2510580_049.json")(using scala.io.Codec.UTF8))(
        _.mkString
      )
      .get

  pureTest("a real grant record is decoded field by field") {
    val decoded = UsGrantJson.decode(realGrant)
    expect(decoded.map(_.description.take(46)) == Right("MRI: TRACK #1: DEVELOPMENT OF A SYSTEM FOR ULT")) and
      expect(
        decoded.map(_.copy(description = "")) == Right(
          UsGrant(
            awardId = "ASST_NON_2510580_049",
            fain = "2510580",
            awardType = "PROJECT GRANT (B)",
            description = "",
            dateSigned = "2026-02-26",
            startDate = "2026-04-01",
            endDate = "2029-03-31",
            lastModified = "2026-03-04",
            totalObligation = Some(BigDecimal("1393726.0")),
            agency = "National Science Foundation",
            subAgency = "National Science Foundation",
            office = "DIVISION ELECTRICAL, COMMUNICATION",
            recipient = "THE LELAND STANFORD JUNIOR UNIVERSITY",
            recipientState = "CA",
            recipientCountry = "USA",
            program = "47.083 Integrative Activities"
          )
        )
      )
  }

  pureTest("a contract record read as a grant has no grant number or programme, and still decodes") {
    val decoded = UsGrantJson.decode(realRecord)
    expect(decoded.map(g => (g.fain, g.program, g.recipient)) == Right(("", "", "BLUEFORS INC")))
  }

  pureTest("a subaward search row is decoded field by field") {
    expect(
      UsSubawardJson.decode(UsAwardFixtures.subawardJson()) == Right(
        UsSubaward(
          primeAwardId = "CONT_AWD_0001_9700_FA870215D0001_9700",
          primeAwardNumber = "0001",
          subawardId = "7000619031",
          subawardType = "sub-contract",
          description = "LABORATORY EQUIPMENT",
          date = "2024-06-27",
          amount = Some(BigDecimal("2232284.76")),
          agency = "Department of Defense",
          subAgency = "Department of the Air Force",
          primeRecipient = "MASSACHUSETTS INSTITUTE OF TECHNOLOGY",
          recipient = "BLUEFORS INC",
          recipientCountry = "USA",
          primePsc = "AC61",
          primeNaics = "541712"
        )
      )
    )
  }

  pureTest("a subaward row without its prime award is refused; missing fields are empty") {
    val bare = UsSubawardJson.decode("""{"prime_award_generated_internal_id":"ASST_NON_X_2100","Sub-Award Amount":-2000.0}""")
    expect(UsSubawardJson.decode("""{"Sub-Award ID":"1"}""").isLeft) and
      expect(bare.map(s => (s.recipient, s.recipientCountry, s.primePsc, s.amount)) ==
        Right(("", "", "", Some(BigDecimal("-2000.0")))))
  }

