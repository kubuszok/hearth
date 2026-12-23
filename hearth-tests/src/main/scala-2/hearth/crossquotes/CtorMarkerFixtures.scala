package hearth
package crossquotes

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class CtorMarkerFixtures(val c: blackbox.Context) extends MacroCommonsScala2 with CtorMarkerFixturesImpl {

  def testEvidenceOfUnsupportedKindImpl: c.Expr[Data] = testEvidenceOfUnsupportedKind

  def testEvidenceOfOtherTypeForSupportedKindImpl: c.Expr[Data] = testEvidenceOfOtherTypeForSupportedKind
}

object CtorMarkerFixtures {

  def testEvidenceOfUnsupportedKind: Data = macro CtorMarkerFixtures.testEvidenceOfUnsupportedKindImpl

  def testEvidenceOfOtherTypeForSupportedKind: Data =
    macro CtorMarkerFixtures.testEvidenceOfOtherTypeForSupportedKindImpl
}
