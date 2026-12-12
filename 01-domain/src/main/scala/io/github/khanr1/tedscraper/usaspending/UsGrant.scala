package io.github.khanr1.tedscraper.usaspending

/** One US federal grant as USAspending.gov reports it (the same award-detail record as a
  * contract, with the assistance fields filled in). A grant names who gets the money and what
  * for; it never names the supplier of the equipment it pays for.
  *
  * @param awardId         USAspending's `generated_unique_award_id`, e.g. `ASST_NON_2510580_049`
  * @param fain            the grant number (Federal Award Identification Number)
  * @param awardType       `PROJECT GRANT (B)`, `COOPERATIVE AGREEMENT (B)`, …
  * @param description     the title, usually followed by the whole abstract
  * @param dateSigned      `yyyy-mm-dd`
  * @param lastModified    `yyyy-mm-dd`, the date of the latest modification
  * @param totalObligation the whole grant so far, in US dollars — not the price of an instrument
  * @param program         the assistance listing the grant was made under: number and title
  */
final case class UsGrant(
    awardId: String,
    fain: String,
    awardType: String,
    description: String,
    dateSigned: String,
    startDate: String,
    endDate: String,
    lastModified: String,
    totalObligation: Option[BigDecimal],
    agency: String,
    subAgency: String,
    office: String,
    recipient: String,
    recipientState: String,
    recipientCountry: String,
    program: String
)
