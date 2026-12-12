package io.github.khanr1.tedscraper.usaspending

/** One US federal contract award as USAspending.gov reports it (the award-detail record of its
  * API, which republishes the Federal Procurement Data System). Unlike a TED notice an award is
  * not immutable: later modifications change `totalObligation` and `lastModified`.
  *
  * Text fields are empty when the record does not give them.
  *
  * @param awardId           USAspending's `generated_unique_award_id`, e.g.
  *                          `CONT_AWD_80GSFC26C0027_8000_-NONE-_-NONE-`
  * @param piid              the contract number (Procurement Instrument Identifier)
  * @param awardType         `PURCHASE ORDER`, `DELIVERY ORDER`, `DEFINITIVE CONTRACT`, `BPA CALL`
  * @param dateSigned        `yyyy-mm-dd`
  * @param lastModified      `yyyy-mm-dd`, the date of the latest modification
  * @param totalObligation   what the government has committed to pay so far, in US dollars
  * @param baseAndAllOptions the value if every option is exercised, in US dollars
  * @param recipientCountry  ISO 3166-1 alpha-3, as published (`USA`, `FIN`)
  * @param psc               Product or Service Code: four digits for goods, a letter first for
  *                          services (`A…` is research and development)
  * @param extentCompeted    the competition code (`A` full and open … `C`, `G` not competed)
  * @param parentPiid        for an order, the number of the contract it was placed under
  */
final case class UsAward(
    awardId: String,
    piid: String,
    awardType: String,
    description: String,
    dateSigned: String,
    lastModified: String,
    totalObligation: Option[BigDecimal],
    baseAndAllOptions: Option[BigDecimal],
    agency: String,
    subAgency: String,
    office: String,
    recipient: String,
    parentRecipient: String,
    recipientCountry: String,
    psc: String,
    pscDescription: String,
    naics: String,
    naicsDescription: String,
    offersReceived: String,
    extentCompeted: String,
    extentCompetedDescription: String,
    solicitationId: String,
    parentPiid: String
)
