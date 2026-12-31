package hearth
package crossquotes

import hearth.data.Data

object CrossQuotesEdgeCasesFixtures {

  @CrossMacro
  def testTypeOfEdgeCases[A]: Data = CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testTypeOfEdgeCases[A])

  @CrossMacro
  def testCtorEdgeCases: Data = CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testCtorEdgeCases)

  @CrossMacro
  def testCtorOfAliasInheritedByPackageObject: Data =
    CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testCtorOfAliasInheritedByPackageObject)

  @CrossMacro
  def testBoundedCtorClaims: Data = CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testBoundedCtorClaims)

  @CrossMacro
  def testBoundedCtorOutsideOfBounds: Data =
    CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testBoundedCtorOutsideOfBounds)

  @CrossMacro
  def testPartialApplicationClaims: Data =
    CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testPartialApplicationClaims)

  @CrossMacro
  def testQuoteEdgeCases: Data = CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testQuoteEdgeCases)

  @CrossMacro
  def testQuoteGenerics[A](value: A): Data =
    CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testQuoteGenerics[A](value))

  @CrossMacro
  def testMacroCallsInQuote[A]: Data = CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testMacroCallsInQuote[A])

  @CrossMacro
  def testUnderscoreLambdaParameterInQuote: List[String] =
    CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testUnderscoreLambdaParameterInQuote)

  @CrossMacro
  def testMacroReadingSplicedArgumentInQuote(config: String): String =
    CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testMacroReadingSplicedArgumentInQuote(config))

  @CrossMacro
  def testMacroOfTheSameModuleInQuote[A]: String =
    CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testMacroOfTheSameModuleInQuote[A])

  @CrossMacro
  def testQuotesWithInferredAndAscribedTypes[A](value: A): Data =
    CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testQuotesWithInferredAndAscribedTypes[A](value))

  @CrossMacro
  def testQuotesInNestedMethods[F[_], A](fa: F[A]): Data =
    CrossMacroBundle[CrossQuotesEdgeCasesFixturesImpl](_.testQuotesInNestedMethodsOf[F, A](fa))
}
