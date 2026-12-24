package hearth
package crossquotes

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class CtorEngineFixtures(val c: blackbox.Context) extends MacroCommonsScala2 with CtorEngineFixturesImpl {

  def testWildcardTypeOfInGenericMethodImpl[A: c.WeakTypeTag]: c.Expr[Data] = testWildcardTypeOfInGenericMethod[A]

  def testWildcardTypeOfAliasesAndBoundsInGenericMethodImpl[A: c.WeakTypeTag]: c.Expr[Data] =
    testWildcardTypeOfAliasesAndBoundsInGenericMethod[A]

  def testAnyKLabelInLambdaImpl[A: c.WeakTypeTag]: c.Expr[Data] = testAnyKLabelInLambda[A]

  def testCtorK1OfAliasFixingAParameterImpl: c.Expr[Data] = testCtorK1OfAliasFixingAParameter

  def testCtor2FromUntypedOfSwappedAliasImpl: c.Expr[Data] = testCtor2FromUntypedOfSwappedAlias

  def testTypeConstructorArityImpl: c.Expr[Data] = testTypeConstructorArity

  def testDecomposedCtorInQuoteImpl[A: c.WeakTypeTag]: c.Expr[Data] = testDecomposedCtorInQuote[A]
}

object CtorEngineFixtures {

  def testWildcardTypeOfInGenericMethod[A]: Data = macro CtorEngineFixtures.testWildcardTypeOfInGenericMethodImpl[A]

  def testWildcardTypeOfAliasesAndBoundsInGenericMethod[A]: Data =
    macro CtorEngineFixtures.testWildcardTypeOfAliasesAndBoundsInGenericMethodImpl[A]

  def testAnyKLabelInLambda[A]: Data = macro CtorEngineFixtures.testAnyKLabelInLambdaImpl[A]

  def testCtorK1OfAliasFixingAParameter: Data = macro CtorEngineFixtures.testCtorK1OfAliasFixingAParameterImpl

  def testCtor2FromUntypedOfSwappedAlias: Data = macro CtorEngineFixtures.testCtor2FromUntypedOfSwappedAliasImpl

  def testTypeConstructorArity: Data = macro CtorEngineFixtures.testTypeConstructorArityImpl

  def testDecomposedCtorInQuote[A]: Data = macro CtorEngineFixtures.testDecomposedCtorInQuoteImpl[A]
}
