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
  def testIntersectionBoundedTypeParamsInQuoteImpl[
      V: c.WeakTypeTag,
      E <: IntersectionTypes.EntryWithLabel[V]: c.WeakTypeTag
  ](
      entry: c.Expr[E]
  ): c.Expr[LabelledHolder[V, E]] =
    testIntersectionBoundedTypeParamsInQuote[V, E](entry)
}

object KebsCrossQuotesFixtures {

  def testSamePackageTypeInQuote: SamePackageBox = macro KebsCrossQuotesFixtures.testSamePackageTypeInQuoteImpl
  def testBoundedTypeParamsInQuote[V, E <: Entry[V]]: Holder[V, E] =
    macro KebsCrossQuotesFixtures.testBoundedTypeParamsInQuoteImpl[V, E]
  def testIntersectionBoundedTypeParamsInQuote[V, E <: IntersectionTypes.EntryWithLabel[V]](
      entry: E
  ): LabelledHolder[V, E] =
    macro KebsCrossQuotesFixtures.testIntersectionBoundedTypeParamsInQuoteImpl[V, E]
}
