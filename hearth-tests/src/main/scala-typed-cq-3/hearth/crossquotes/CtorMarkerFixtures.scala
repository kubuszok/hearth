package hearth
package crossquotes

import hearth.data.Data

import scala.quoted.*

final private class CtorMarkerFixtures(q: Quotes) extends MacroCommonsScala3(using q), CtorMarkerFixturesImpl

object CtorMarkerFixtures {

  inline def testEvidenceOfUnsupportedKind: Data = ${ testEvidenceOfUnsupportedKindImpl }
  private def testEvidenceOfUnsupportedKindImpl(using q: Quotes): Expr[Data] =
    new CtorMarkerFixtures(q).testEvidenceOfUnsupportedKind

  inline def testEvidenceOfOtherTypeForSupportedKind: Data = ${ testEvidenceOfOtherTypeForSupportedKindImpl }
  private def testEvidenceOfOtherTypeForSupportedKindImpl(using q: Quotes): Expr[Data] =
    new CtorMarkerFixtures(q).testEvidenceOfOtherTypeForSupportedKind
}
