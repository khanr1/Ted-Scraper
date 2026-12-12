package io.github.khanr1.tedscraper.usaspending

/** One subaward as USAspending.gov reports it: what the holder of a federal contract or grant
  * (the prime recipient — a university, a contractor-run national laboratory, a company) paid a
  * supplier or partner under that award. The primes report these themselves, and only above a
  * threshold ($30,000 since 2015), so the data is incomplete and its descriptions are often no
  * more than "LABORATORY EQUIPMENT".
  *
  * A subaward has no identifier of its own in the data: `subawardId` is the number the prime gave
  * it, and one number can come back with several dates and amounts (later increases, corrections,
  * which can be negative).
  *
  * @param primeAwardId     USAspending's id of the prime award, e.g.
  *                         `CONT_AWD_0001_9700_FA870215D0001_9700` or `ASST_NON_W911NF2310077_2100`
  * @param primeAwardNumber the prime award's contract or grant number as published (`0001`)
  * @param subawardType     `sub-contract` or `sub-grant`
  * @param date             `yyyy-mm-dd`
  * @param amount           in US dollars
  * @param recipientCountry as published: alpha-3 in most records (`USA`), alpha-2 in some (`FI`)
  * @param primePsc         the Product or Service Code of the prime contract — what the
  *                         government buys from the prime, not what the prime buys here
  */
final case class UsSubaward(
    primeAwardId: String,
    primeAwardNumber: String,
    subawardId: String,
    subawardType: String,
    description: String,
    date: String,
    amount: Option[BigDecimal],
    agency: String,
    subAgency: String,
    primeRecipient: String,
    recipient: String,
    recipientCountry: String,
    primePsc: String,
    primeNaics: String
)
