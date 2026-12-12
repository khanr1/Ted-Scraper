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
