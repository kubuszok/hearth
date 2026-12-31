package hearth
package crossquotes

import hearth.data.Data

object CtorEngineFixtures {

  @CrossMacro
  def testWildcardTypeOfInGenericMethod[A]: Data =
    CrossMacroBundle[CtorEngineFixturesImpl](_.testWildcardTypeOfInGenericMethod[A])

  @CrossMacro
  def testWildcardTypeOfAliasesAndBoundsInGenericMethod[A]: Data =
    CrossMacroBundle[CtorEngineFixturesImpl](_.testWildcardTypeOfAliasesAndBoundsInGenericMethod[A])

  @CrossMacro
  def testAnyKLabelInLambda[A]: Data = CrossMacroBundle[CtorEngineFixturesImpl](_.testAnyKLabelInLambda[A])

  @CrossMacro
  def testCtorK1OfAliasFixingAParameter: Data =
    CrossMacroBundle[CtorEngineFixturesImpl](_.testCtorK1OfAliasFixingAParameter)

  @CrossMacro
  def testCtor2FromUntypedOfSwappedAlias: Data =
    CrossMacroBundle[CtorEngineFixturesImpl](_.testCtor2FromUntypedOfSwappedAlias)

  @CrossMacro
  def testTypeConstructorArity: Data = CrossMacroBundle[CtorEngineFixturesImpl](_.testTypeConstructorArity)

  @CrossMacro
  def testDecomposedCtorInQuote[A]: Data = CrossMacroBundle[CtorEngineFixturesImpl](_.testDecomposedCtorInQuote[A])
}
