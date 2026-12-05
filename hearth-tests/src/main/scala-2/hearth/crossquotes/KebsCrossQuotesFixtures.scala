package hearth
package crossquotes

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class KebsCrossQuotesFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with KebsCrossQuotesFixturesImpl {

  def testSamePackageTypeInQuoteImpl: c.Expr[SamePackageBox] = testSamePackageTypeInQuote
  def testBoundedTypeParamsInQuoteImpl[V: c.WeakTypeTag, E <: Entry[V]: c.WeakTypeTag]: c.Expr[Holder[V, E]] =
    testBoundedTypeParamsInQuote[V, E]
}

object KebsCrossQuotesFixtures {

  def testSamePackageTypeInQuote: SamePackageBox = macro KebsCrossQuotesFixtures.testSamePackageTypeInQuoteImpl
  def testBoundedTypeParamsInQuote[V, E <: Entry[V]]: Holder[V, E] =
    macro KebsCrossQuotesFixtures.testBoundedTypeParamsInQuoteImpl[V, E]
}
