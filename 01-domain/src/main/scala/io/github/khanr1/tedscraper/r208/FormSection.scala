package io.github.khanr1.tedscraper.r208

import io.github.khanr1.tedscraper.common.types.Language

case class FormSection(forms: List[FormBody])

// Every notice's whole content is repeated once per language as sibling FORM_SECTION
// children (each an independent copy of the same F0X form). `language` exposes which
// one a given FormBody is, so callers can pick a single preferred-language copy instead
// of rendering every language's copy as separate output.
sealed trait FormBody:
  def language: Language

case class PriorInformationForm(data: F01PriorInformation)              extends FormBody { def language = data.meta.language }
case class ContractNoticeForm(data: F02ContractNotice)                   extends FormBody { def language = data.meta.language }
case class ContractAwardForm(data: F03ContractAward)                     extends FormBody { def language = data.meta.language }
case class PeriodicIndicativeUtilitiesForm(data: F04PeriodicIndicativeUtilities) extends FormBody { def language = data.meta.language }
case class ContractUtilitiesForm(data: F05ContractUtilities)             extends FormBody { def language = data.meta.language }
case class ContractAwardUtilitiesForm(data: F06ContractAwardUtilities)   extends FormBody { def language = data.meta.language }
case class QualificationSystemUtilitiesForm(data: F07QualificationSystemUtilities) extends FormBody { def language = data.meta.language }
case class BuyerProfileForm(data: F08BuyerProfile)                       extends FormBody { def language = data.meta.language }
case class SimplifiedContractForm(data: F09SimplifiedContract)           extends FormBody { def language = data.meta.language }
case class ConcessionForm(data: F10Concession)                           extends FormBody { def language = data.meta.language }
case class ContractConcessionaireForm(data: F11ContractConcessionaire)   extends FormBody { def language = data.meta.language }
case class DesignContestForm(data: F12DesignContest)                     extends FormBody { def language = data.meta.language }
case class ResultDesignContestForm(data: F13ResultDesignContest)         extends FormBody { def language = data.meta.language }
case class AdditionalInformationCorrigendumForm(data: F14AdditionalInformationCorrigendum) extends FormBody { def language = data.meta.language }
case class VeatForm(data: F15VeatNotice)                                  extends FormBody { def language = data.meta.language }
case class PriorInformationDefenceForm(data: F16PriorInformationDefence) extends FormBody { def language = data.meta.language }
case class ContractDefenceForm(data: F17ContractDefence)                 extends FormBody { def language = data.meta.language }
case class ContractAwardDefenceForm(data: F18ContractAwardDefence)       extends FormBody { def language = data.meta.language }
case class ContractSubDefenceForm(data: F19ContractSubDefence)           extends FormBody { def language = data.meta.language }
case class PriorInformationMoveForm(data: T01PriorInformationMove)       extends FormBody { def language = data.meta.language }
case class ContractMoveForm(data: T02ContractMove)                        extends FormBody { def language = data.meta.language }
case class OtherNoticeForm(data: OthNot)                                  extends FormBody { def language = data.language }
case class EeigForm(data: Eeig)                                           extends FormBody { def language = data.language }