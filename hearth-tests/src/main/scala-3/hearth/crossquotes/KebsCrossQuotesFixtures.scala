package hearth
package crossquotes

import scala.quoted.*

final private class KebsCrossQuotesFixtures(q: Quotes) extends MacroCommonsScala3(using q), KebsCrossQuotesFixturesImpl

object KebsCrossQuotesFixtures {

  inline def testSamePackageTypeInQuote: SamePackageBox = ${ testSamePackageTypeInQuoteImpl }
  inline def testBoundedTypeParamsInQuote[V, E <: Entry[V]]: Holder[V, E] = ${ testBoundedTypeParamsInQuoteImpl[V, E] }
  inline def testIntersectionBoundedTypeParamsInQuote[V, E <: Entry[V] & LabelledEntry[V]](
      inline entry: E
  ): LabelledHolder[V, E] = ${ testIntersectionBoundedTypeParamsInQuoteImpl[V, E]('entry) }

  private def testSamePackageTypeInQuoteImpl(using q: Quotes): Expr[SamePackageBox] =
    new KebsCrossQuotesFixtures(q).testSamePackageTypeInQuote
  private def testBoundedTypeParamsInQuoteImpl[V: Type, E <: Entry[V]: Type](using q: Quotes): Expr[Holder[V, E]] =
    new KebsCrossQuotesFixtures(q).testBoundedTypeParamsInQuote[V, E]
  private def testIntersectionBoundedTypeParamsInQuoteImpl[V: Type, E <: Entry[V] & LabelledEntry[V]: Type](
      entry: Expr[E]
  )(using q: Quotes): Expr[LabelledHolder[V, E]] =
    new KebsCrossQuotesFixtures(q).testIntersectionBoundedTypeParamsInQuote[V, E](entry)
}
