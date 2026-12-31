package hearth
package crossquotes

object KebsCrossQuotesFixtures {

  @CrossMacro
  def testSamePackageTypeInQuote: SamePackageBox =
    CrossMacroBundle[KebsCrossQuotesFixturesImpl](_.testSamePackageTypeInQuote)

  @CrossMacro
  def testBoundedTypeParamsInQuote[V, E <: Entry[V]]: Holder[V, E] =
    CrossMacroBundle[KebsCrossQuotesFixturesImpl](_.testBoundedTypeParamsInQuote[V, E])

  @CrossMacro
  def testIntersectionBoundedTypeParamsInQuote[V, E <: IntersectionTypes.EntryWithLabel[V]](
      entry: E
  ): LabelledHolder[V, E] =
    CrossMacroBundle[KebsCrossQuotesFixturesImpl](_.testIntersectionBoundedTypeParamsInQuote[V, E](entry))
}
