package hearth
package crossquotes

import hearth.data.Data

object CtorMarkerFixtures {

  @CrossMacro
  def testEvidenceOfUnsupportedKind: Data = CrossMacroBundle[CtorMarkerFixturesImpl](_.testEvidenceOfUnsupportedKind)

  @CrossMacro
  def testEvidenceOfOtherTypeForSupportedKind: Data =
    CrossMacroBundle[CtorMarkerFixturesImpl](_.testEvidenceOfOtherTypeForSupportedKind)
}
