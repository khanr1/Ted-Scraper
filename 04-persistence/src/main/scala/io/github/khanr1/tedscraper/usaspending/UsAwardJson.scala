package io.github.khanr1.tedscraper
package usaspending

import io.circe.{ACursor, Json}
import io.circe.parser

/** What the decoders of USAspending records share: every field is optional in a record and
  * becomes an empty text or `None`.
  */
private[usaspending] object UsJson:

  private def norm(s: String): String = s.replaceAll("\\s+", " ").trim

  // Some fields are a text in one record and a number in another (`number_of_offers_received`).
  def text(c: ACursor): String =
    c.focus
      .flatMap(j => j.asString.orElse(j.asNumber.map(_.toString)))
      .map(norm)
      .getOrElse("")

  def amount(c: ACursor): Option[BigDecimal] =
    c.focus.flatMap(j =>
      j.asNumber.flatMap(_.toBigDecimal).orElse(j.asString.flatMap(s => scala.util.Try(BigDecimal(s.trim)).toOption))
    )

/** Decodes the award-detail record of the USAspending API (`/api/v2/awards/<id>/`) into a
  * [[UsAward]]. Only the award id is required.
  */
object UsAwardJson:
  import UsJson.{amount, text}

  def decode(rawJson: String): Either[String, UsAward] =
    parser.parse(rawJson).left.map(e => s"not JSON: ${e.message}").flatMap(decode)

  def decode(json: Json): Either[String, UsAward] =
    val c = json.hcursor
    val contract = c.downField("latest_transaction_contract_data")
    val agency = c.downField("awarding_agency")
    val recipient = c.downField("recipient")
    val awardId = text(c.downField("generated_unique_award_id"))
    if awardId.isEmpty then Left("no generated_unique_award_id: not an award record")
    else
      Right(
        UsAward(
          awardId = awardId,
          piid = text(c.downField("piid")),
          awardType = text(c.downField("type_description")),
          description = text(c.downField("description")),
          dateSigned = text(c.downField("date_signed")),
          lastModified = text(c.downField("period_of_performance").downField("last_modified_date")),
          totalObligation = amount(c.downField("total_obligation")),
          baseAndAllOptions = amount(c.downField("base_and_all_options")),
          agency = text(agency.downField("toptier_agency").downField("name")),
          subAgency = text(agency.downField("subtier_agency").downField("name")),
          office = text(agency.downField("office_agency_name")),
          recipient = text(recipient.downField("recipient_name")),
          parentRecipient = text(recipient.downField("parent_recipient_name")),
          recipientCountry = text(recipient.downField("location").downField("location_country_code")),
          psc = text(contract.downField("product_or_service_code")),
          pscDescription = text(contract.downField("product_or_service_description")),
          naics = text(contract.downField("naics")),
          naicsDescription = text(contract.downField("naics_description")),
          offersReceived = text(contract.downField("number_of_offers_received")),
          extentCompeted = text(contract.downField("extent_competed")),
          extentCompetedDescription = text(contract.downField("extent_competed_description")),
          solicitationId = text(contract.downField("solicitation_identifier")),
          parentPiid = text(c.downField("parent_award").downField("piid"))
        )
      )

/** Decodes the same award-detail record into a [[UsGrant]], for an assistance award. */
object UsGrantJson:
  import UsJson.{amount, text}

  def decode(rawJson: String): Either[String, UsGrant] =
    parser.parse(rawJson).left.map(e => s"not JSON: ${e.message}").flatMap(decode)

  def decode(json: Json): Either[String, UsGrant] =
    val c = json.hcursor
    val agency = c.downField("awarding_agency")
    val recipient = c.downField("recipient")
    val period = c.downField("period_of_performance")
    val listing = c.downField("cfda_info").downArray
    val awardId = text(c.downField("generated_unique_award_id"))
    if awardId.isEmpty then Left("no generated_unique_award_id: not an award record")
    else
      Right(
        UsGrant(
          awardId = awardId,
          fain = text(c.downField("fain")),
          awardType = text(c.downField("type_description")),
          description = text(c.downField("description")),
          dateSigned = text(c.downField("date_signed")),
          startDate = text(period.downField("start_date")),
          endDate = text(period.downField("end_date")),
          lastModified = text(period.downField("last_modified_date")),
          totalObligation = amount(c.downField("total_obligation")),
          agency = text(agency.downField("toptier_agency").downField("name")),
          subAgency = text(agency.downField("subtier_agency").downField("name")),
          office = text(agency.downField("office_agency_name")),
          recipient = text(recipient.downField("recipient_name")),
          recipientState = text(recipient.downField("location").downField("state_code")),
          recipientCountry = text(recipient.downField("location").downField("location_country_code")),
          program = List(text(listing.downField("cfda_number")), text(listing.downField("cfda_title")))
            .filter(_.nonEmpty)
            .mkString(" ")
        )
      )

/** Decodes one row of a subaward search (`/api/v2/search/spending_by_award/` with
  * `"subawards": true`) into a [[UsSubaward]]. Only the id of the prime award is required.
  */
object UsSubawardJson:
  import UsJson.{amount, text}

  /** The fields a subaward search has to ask for. */
  val fields: List[String] = List(
    "Sub-Award ID", "Sub-Award Type", "Sub-Awardee Name", "Sub-Award Date", "Sub-Award Amount",
    "Sub-Award Description", "Sub-Recipient Location", "Awarding Agency", "Awarding Sub Agency",
    "Prime Award ID", "Prime Recipient Name", "prime_award_generated_internal_id", "PSC", "NAICS"
  )

  def decode(rawJson: String): Either[String, UsSubaward] =
    parser.parse(rawJson).left.map(e => s"not JSON: ${e.message}").flatMap(decode)

  def decode(json: Json): Either[String, UsSubaward] =
    val c = json.hcursor
    val primeAwardId = text(c.downField("prime_award_generated_internal_id"))
    if primeAwardId.isEmpty then Left("no prime_award_generated_internal_id: not a subaward row")
    else
      Right(
        UsSubaward(
          primeAwardId = primeAwardId,
          primeAwardNumber = text(c.downField("Prime Award ID")),
          subawardId = text(c.downField("Sub-Award ID")),
          subawardType = text(c.downField("Sub-Award Type")),
          description = text(c.downField("Sub-Award Description")),
          date = text(c.downField("Sub-Award Date")),
          amount = amount(c.downField("Sub-Award Amount")),
          agency = text(c.downField("Awarding Agency")),
          subAgency = text(c.downField("Awarding Sub Agency")),
          primeRecipient = text(c.downField("Prime Recipient Name")),
          recipient = text(c.downField("Sub-Awardee Name")),
          recipientCountry = text(c.downField("Sub-Recipient Location").downField("location_country_code")),
          primePsc = text(c.downField("PSC").downField("code")),
          primeNaics = text(c.downField("NAICS").downField("code"))
        )
      )
