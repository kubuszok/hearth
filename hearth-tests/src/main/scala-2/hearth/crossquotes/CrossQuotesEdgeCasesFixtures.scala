package hearth
package crossquotes

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class CrossQuotesEdgeCasesFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with CrossQuotesEdgeCasesFixturesImpl {

  def testTypeOfEdgeCasesImpl[A: c.WeakTypeTag]: c.Expr[Data] = testTypeOfEdgeCases[A]

  def testCtorEdgeCasesImpl: c.Expr[Data] = testCtorEdgeCases

  def testCtorOfAliasInheritedByPackageObjectImpl: c.Expr[Data] = testCtorOfAliasInheritedByPackageObject

  def testBoundedCtorClaimsImpl: c.Expr[Data] = testBoundedCtorClaims

  def testBoundedCtorOutsideOfBoundsImpl: c.Expr[Data] = testBoundedCtorOutsideOfBounds

  def testPartialApplicationClaimsImpl: c.Expr[Data] = testPartialApplicationClaims

  def testQuoteEdgeCasesImpl: c.Expr[Data] = testQuoteEdgeCases

  def testQuoteGenericsImpl[A: c.WeakTypeTag](value: c.Expr[A]): c.Expr[Data] = testQuoteGenerics[A](value)

  def testMacroCallsInQuoteImpl[A: c.WeakTypeTag]: c.Expr[Data] = testMacroCallsInQuote[A]

  def testUnderscoreLambdaParameterInQuoteImpl: c.Expr[List[String]] = testUnderscoreLambdaParameterInQuote

  def testMacroReadingSplicedArgumentInQuoteImpl(config: c.Expr[String]): c.Expr[String] =
    testMacroReadingSplicedArgumentInQuote(config)

  def testMacroOfTheSameModuleInQuoteImpl[A: c.WeakTypeTag]: c.Expr[String] = testMacroOfTheSameModuleInQuote[A]

  def testQuotesInNestedMethodsImpl[F[_], A: c.WeakTypeTag](fa: c.Expr[F[A]])(implicit
      F: c.WeakTypeTag[F[Any]]
  ): c.Expr[Data] = testQuotesInNestedMethods[F, A](Type.Ctor1.of[F], fa)

  def testQuotesWithInferredAndAscribedTypesImpl[A: c.WeakTypeTag](value: c.Expr[A]): c.Expr[Data] =
    testQuotesWithInferredAndAscribedTypes[A](value)
}

object CrossQuotesEdgeCasesFixtures {

  def testTypeOfEdgeCases[A]: Data = macro CrossQuotesEdgeCasesFixtures.testTypeOfEdgeCasesImpl[A]

  def testCtorEdgeCases: Data = macro CrossQuotesEdgeCasesFixtures.testCtorEdgeCasesImpl

  def testCtorOfAliasInheritedByPackageObject: Data =
    macro CrossQuotesEdgeCasesFixtures.testCtorOfAliasInheritedByPackageObjectImpl

  def testBoundedCtorClaims: Data = macro CrossQuotesEdgeCasesFixtures.testBoundedCtorClaimsImpl

  def testBoundedCtorOutsideOfBounds: Data = macro CrossQuotesEdgeCasesFixtures.testBoundedCtorOutsideOfBoundsImpl

  def testPartialApplicationClaims: Data = macro CrossQuotesEdgeCasesFixtures.testPartialApplicationClaimsImpl

  def testQuoteEdgeCases: Data = macro CrossQuotesEdgeCasesFixtures.testQuoteEdgeCasesImpl

  def testQuoteGenerics[A](value: A): Data = macro CrossQuotesEdgeCasesFixtures.testQuoteGenericsImpl[A]

  def testMacroCallsInQuote[A]: Data = macro CrossQuotesEdgeCasesFixtures.testMacroCallsInQuoteImpl[A]

  def testUnderscoreLambdaParameterInQuote: List[String] =
    macro CrossQuotesEdgeCasesFixtures.testUnderscoreLambdaParameterInQuoteImpl

  def testMacroReadingSplicedArgumentInQuote(config: String): String =
    macro CrossQuotesEdgeCasesFixtures.testMacroReadingSplicedArgumentInQuoteImpl

  def testMacroOfTheSameModuleInQuote[A]: String =
    macro CrossQuotesEdgeCasesFixtures.testMacroOfTheSameModuleInQuoteImpl[A]

  def testQuotesInNestedMethods[F[_], A](fa: F[A]): Data =
    macro CrossQuotesEdgeCasesFixtures.testQuotesInNestedMethodsImpl[F, A]

  def testQuotesWithInferredAndAscribedTypes[A](value: A): Data =
    macro CrossQuotesEdgeCasesFixtures.testQuotesWithInferredAndAscribedTypesImpl[A]
}
