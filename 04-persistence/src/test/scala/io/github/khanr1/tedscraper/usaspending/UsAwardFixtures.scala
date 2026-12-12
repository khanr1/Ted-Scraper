package io.github.khanr1.tedscraper
package usaspending

/** A [[UsAward]] with only the fields a test cares about. */
object UsAwardFixtures:

  def award(
      awardId: String = "CONT_AWD_P1_1341_-NONE-_-NONE-",
      piid: String = "P1",
      awardType: String = "PURCHASE ORDER",
      description: String = "",
      dateSigned: String = "2024-06-13",
      lastModified: String = "2024-06-13",
      totalObligation: Option[BigDecimal] = Some(BigDecimal("500000.00")),
      subAgency: String = "National Institute of Standards and Technology",
      office: String = "DEPT OF COMMERCE NIST",
      recipient: String = "ACME SCIENTIFIC INC",
      recipientCountry: String = "USA",
      psc: String = "6640",
      naics: String = "334516",
      offersReceived: String = "",
      extentCompeted: String = "A",
      extentCompetedDescription: String = "FULL AND OPEN COMPETITION",
      solicitationId: String = "",
      parentPiid: String = ""
  ): UsAward =
    UsAward(
      awardId = awardId,
      piid = piid,
      awardType = awardType,
      description = description,
      dateSigned = dateSigned,
      lastModified = lastModified,
      totalObligation = totalObligation,
      baseAndAllOptions = totalObligation,
      agency = "Department of Commerce",
      subAgency = subAgency,
      office = office,
      recipient = recipient,
      parentRecipient = recipient,
      recipientCountry = recipientCountry,
      psc = psc,
      pscDescription = "",
      naics = naics,
      naicsDescription = "",
      offersReceived = offersReceived,
      extentCompeted = extentCompeted,
      extentCompetedDescription = extentCompetedDescription,
      solicitationId = solicitationId,
      parentPiid = parentPiid
    )

  /** The smallest record the decoder accepts as an award. */
  def minimalJson(awardId: String, lastModified: String = "2024-06-13"): String =
    s"""{"generated_unique_award_id":"$awardId","piid":"P1",""" +
      s""""period_of_performance":{"last_modified_date":"$lastModified"}}"""
