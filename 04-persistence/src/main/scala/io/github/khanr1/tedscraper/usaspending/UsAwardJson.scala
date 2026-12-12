package io.github.khanr1.tedscraper
package usaspending

import io.circe.{ACursor, Json}
import io.circe.parser

/** Decodes the award-detail record of the USAspending API (`/api/v2/awards/<id>/`) into a
  * [[UsAward]]. Only the award id is required; everything else is optional in the record and
  * becomes an empty text or `None`.
  */
object UsAwardJson:

  private def norm(s: String): String = s.replaceAll("\\s+", " ").trim

  // Some fields are a text in one record and a number in another (`number_of_offers_received`).
  private def text(c: ACursor): String =
    c.focus
      .flatMap(j => j.asString.orElse(j.asNumber.map(_.toString)))
      .map(norm)
      .getOrElse("")

  private def amount(c: ACursor): Option[BigDecimal] =
    c.focus.flatMap(j =>
      j.asNumber.flatMap(_.toBigDecimal).orElse(j.asString.flatMap(s => scala.util.Try(BigDecimal(s.trim)).toOption))
    )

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
