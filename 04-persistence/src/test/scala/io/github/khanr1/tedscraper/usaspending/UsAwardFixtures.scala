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

  def grant(
      awardId: String = "ASST_NON_G1_049",
      description: String = "MRI: ACQUISITION OF A DILUTION REFRIGERATOR",
      dateSigned: String = "2024-06-13",
      lastModified: String = "2024-06-13",
      totalObligation: Option[BigDecimal] = Some(BigDecimal("500000")),
      agency: String = "National Science Foundation",
      recipient: String = "ACME UNIVERSITY",
      program: String = "47.049 Mathematical and Physical Sciences"
  ): UsGrant =
    UsGrant(
      awardId = awardId,
      fain = awardId.stripPrefix("ASST_NON_").takeWhile(_ != '_'),
      awardType = "PROJECT GRANT (B)",
      description = description,
      dateSigned = dateSigned,
      startDate = dateSigned,
      endDate = "2027-06-12",
      lastModified = lastModified,
      totalObligation = totalObligation,
      agency = agency,
      subAgency = agency,
      office = "DIVISION OF MATERIALS RESEARCH",
      recipient = recipient,
      recipientState = "CA",
      recipientCountry = "USA",
      program = program
    )

  def subaward(
      primeAwardId: String = "CONT_AWD_0001_9700_FA870215D0001_9700",
      subawardId: String = "7000619031",
      subawardType: String = "sub-contract",
      description: String = "LABORATORY EQUIPMENT",
      date: String = "2024-06-27",
      amount: Option[BigDecimal] = Some(BigDecimal("2232284.76")),
      agency: String = "Department of Defense",
      subAgency: String = "Department of the Air Force",
      primeRecipient: String = "MASSACHUSETTS INSTITUTE OF TECHNOLOGY",
      recipient: String = "BLUEFORS INC",
      recipientCountry: String = "USA",
      primePsc: String = "AC61"
  ): UsSubaward =
    UsSubaward(
      primeAwardId = primeAwardId,
      primeAwardNumber = "0001",
      subawardId = subawardId,
      subawardType = subawardType,
      description = description,
      date = date,
      amount = amount,
      agency = agency,
      subAgency = subAgency,
      primeRecipient = primeRecipient,
      recipient = recipient,
      recipientCountry = recipientCountry,
      primePsc = primePsc,
      primeNaics = "541712"
    )

  /** One row of a subaward search, in the shape the API serves (a real row, shortened). */
  def subawardJson(
      primeAwardId: String = "CONT_AWD_0001_9700_FA870215D0001_9700",
      subawardId: String = "7000619031",
      amount: String = "2232284.76",
      description: String = "LABORATORY EQUIPMENT"
  ): String =
    s"""{"internal_id":"$subawardId","prime_award_internal_id":104029019,"Sub-Award ID":"$subawardId",""" +
      s""""Sub-Award Type":"sub-contract","Sub-Awardee Name":"BLUEFORS INC","Sub-Award Date":"2024-06-27",""" +
      s""""Sub-Award Amount":$amount,"Sub-Award Description":"$description",""" +
      s""""Sub-Recipient Location":{"location_country_code":"USA","state_code":"NY","city_name":"BROOKLYN"},""" +
      s""""Awarding Agency":"Department of Defense","Awarding Sub Agency":"Department of the Air Force",""" +
      s""""Prime Award ID":"0001","Prime Recipient Name":"MASSACHUSETTS INSTITUTE OF TECHNOLOGY",""" +
      s""""prime_award_generated_internal_id":"$primeAwardId",""" +
      s""""PSC":{"code":"AC61","description":"R&D- DEFENSE SYSTEM"},"NAICS":{"code":"541712","description":"R&D"}}"""

