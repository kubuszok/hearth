package hearth
package crossquotes

import hearth.data.Data

import scala.quoted.*

final private class CrossQuotesEdgeCasesFixtures(q: Quotes)
    extends MacroCommonsScala3(using q),
      CrossQuotesEdgeCasesFixturesImpl {

  def ctorOf[F[_]: scala.quoted.Type]: Type.Ctor1[F] = Type.Ctor1.of[F]
}

object CrossQuotesEdgeCasesFixtures {

  inline def testTypeOfEdgeCases[A]: Data = ${ testTypeOfEdgeCasesImpl[A] }
  private def testTypeOfEdgeCasesImpl[A: Type](using q: Quotes): Expr[Data] =
    new CrossQuotesEdgeCasesFixtures(q).testTypeOfEdgeCases[A]

  inline def testCtorEdgeCases: Data = ${ testCtorEdgeCasesImpl }
  private def testCtorEdgeCasesImpl(using q: Quotes): Expr[Data] =
    new CrossQuotesEdgeCasesFixtures(q).testCtorEdgeCases

  inline def testCtorOfAliasInheritedByPackageObject: Data = ${ testCtorOfAliasInheritedByPackageObjectImpl }
  private def testCtorOfAliasInheritedByPackageObjectImpl(using q: Quotes): Expr[Data] =
    new CrossQuotesEdgeCasesFixtures(q).testCtorOfAliasInheritedByPackageObject

  inline def testBoundedCtorClaims: Data = ${ testBoundedCtorClaimsImpl }
  private def testBoundedCtorClaimsImpl(using q: Quotes): Expr[Data] =
    new CrossQuotesEdgeCasesFixtures(q).testBoundedCtorClaims

  inline def testBoundedCtorOutsideOfBounds: Data = ${ testBoundedCtorOutsideOfBoundsImpl }
  private def testBoundedCtorOutsideOfBoundsImpl(using q: Quotes): Expr[Data] =
    new CrossQuotesEdgeCasesFixtures(q).testBoundedCtorOutsideOfBounds

  inline def testPartialApplicationClaims: Data = ${ testPartialApplicationClaimsImpl }
  private def testPartialApplicationClaimsImpl(using q: Quotes): Expr[Data] =
    new CrossQuotesEdgeCasesFixtures(q).testPartialApplicationClaims

  inline def testQuoteEdgeCases: Data = ${ testQuoteEdgeCasesImpl }
  private def testQuoteEdgeCasesImpl(using q: Quotes): Expr[Data] =
    new CrossQuotesEdgeCasesFixtures(q).testQuoteEdgeCases

  inline def testQuoteGenerics[A](inline value: A): Data = ${ testQuoteGenericsImpl[A]('value) }
  private def testQuoteGenericsImpl[A: Type](value: Expr[A])(using q: Quotes): Expr[Data] =
    new CrossQuotesEdgeCasesFixtures(q).testQuoteGenerics[A](value)

  inline def testMacroCallsInQuote[A]: Data = ${ testMacroCallsInQuoteImpl[A] }
  private def testMacroCallsInQuoteImpl[A: Type](using q: Quotes): Expr[Data] =
    new CrossQuotesEdgeCasesFixtures(q).testMacroCallsInQuote[A]

  inline def testUnderscoreLambdaParameterInQuote: List[String] = ${ testUnderscoreLambdaParameterInQuoteImpl }
  private def testUnderscoreLambdaParameterInQuoteImpl(using q: Quotes): Expr[List[String]] =
    new CrossQuotesEdgeCasesFixtures(q).testUnderscoreLambdaParameterInQuote

  inline def testMacroReadingSplicedArgumentInQuote(inline config: String): String = ${
    testMacroReadingSplicedArgumentInQuoteImpl('config)
  }
  private def testMacroReadingSplicedArgumentInQuoteImpl(config: Expr[String])(using q: Quotes): Expr[String] =
    new CrossQuotesEdgeCasesFixtures(q).testMacroReadingSplicedArgumentInQuote(config)

  inline def testMacroOfTheSameModuleInQuote[A]: String = ${ testMacroOfTheSameModuleInQuoteImpl[A] }
  private def testMacroOfTheSameModuleInQuoteImpl[A: Type](using q: Quotes): Expr[String] =
    new CrossQuotesEdgeCasesFixtures(q).testMacroOfTheSameModuleInQuote[A]

  inline def testQuotesInNestedMethods[F[_], A](inline fa: F[A]): Data = ${ testQuotesInNestedMethodsImpl[F, A]('fa) }
  private def testQuotesInNestedMethodsImpl[F[_]: Type, A: Type](fa: Expr[F[A]])(using q: Quotes): Expr[Data] = {
    val fixtures = new CrossQuotesEdgeCasesFixtures(q)
    fixtures.testQuotesInNestedMethods[F, A](fixtures.ctorOf[F], fa)
  }

  inline def testQuotesWithInferredAndAscribedTypes[A](inline value: A): Data = ${
    testQuotesWithInferredAndAscribedTypesImpl[A]('value)
  }
  private def testQuotesWithInferredAndAscribedTypesImpl[A: Type](value: Expr[A])(using q: Quotes): Expr[Data] =
    new CrossQuotesEdgeCasesFixtures(q).testQuotesWithInferredAndAscribedTypes[A](value)
}
