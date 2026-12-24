package hearth
package crossquotes

import hearth.data.Data

import scala.quoted.*

final private class CtorEngineFixtures(q: Quotes) extends MacroCommonsScala3(using q), CtorEngineFixturesImpl

object CtorEngineFixtures {

  inline def testWildcardTypeOfInGenericMethod[A]: Data = ${ testWildcardTypeOfInGenericMethodImpl[A] }
  private def testWildcardTypeOfInGenericMethodImpl[A: Type](using q: Quotes): Expr[Data] =
    new CtorEngineFixtures(q).testWildcardTypeOfInGenericMethod[A]

  inline def testWildcardTypeOfAliasesAndBoundsInGenericMethod[A]: Data = ${
    testWildcardTypeOfAliasesAndBoundsInGenericMethodImpl[A]
  }
  private def testWildcardTypeOfAliasesAndBoundsInGenericMethodImpl[A: Type](using q: Quotes): Expr[Data] =
    new CtorEngineFixtures(q).testWildcardTypeOfAliasesAndBoundsInGenericMethod[A]

  inline def testAnyKLabelInLambda[A]: Data = ${ testAnyKLabelInLambdaImpl[A] }
  private def testAnyKLabelInLambdaImpl[A: Type](using q: Quotes): Expr[Data] =
    new CtorEngineFixtures(q).testAnyKLabelInLambda[A]

  inline def testCtorK1OfAliasFixingAParameter: Data = ${ testCtorK1OfAliasFixingAParameterImpl }
  private def testCtorK1OfAliasFixingAParameterImpl(using q: Quotes): Expr[Data] =
    new CtorEngineFixtures(q).testCtorK1OfAliasFixingAParameter

  inline def testCtor2FromUntypedOfSwappedAlias: Data = ${ testCtor2FromUntypedOfSwappedAliasImpl }
  private def testCtor2FromUntypedOfSwappedAliasImpl(using q: Quotes): Expr[Data] =
    new CtorEngineFixtures(q).testCtor2FromUntypedOfSwappedAlias

  inline def testTypeConstructorArity: Data = ${ testTypeConstructorArityImpl }
  private def testTypeConstructorArityImpl(using q: Quotes): Expr[Data] =
    new CtorEngineFixtures(q).testTypeConstructorArity

  inline def testDecomposedCtorInQuote[A]: Data = ${ testDecomposedCtorInQuoteImpl[A] }
  private def testDecomposedCtorInQuoteImpl[A: Type](using q: Quotes): Expr[Data] =
    new CtorEngineFixtures(q).testDecomposedCtorInQuote[A]
}
