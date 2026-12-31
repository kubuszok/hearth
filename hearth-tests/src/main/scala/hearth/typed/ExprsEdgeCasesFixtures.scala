package hearth
package typed

import hearth.data.Data

object ExprsEdgeCasesFixtures extends ExprsEdgeCasesFixturesVersionSpecific {

  @CrossMacro
  def testExprTpe[A](expr: A): Data = CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testExprTpe[A](expr))

  @CrossMacro
  def testExistentialExpr[A](expr: A): Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testExistentialExpr[A](expr))

  @CrossMacro
  def testSummoningOutcome[A]: Data = CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSummoningOutcome[A])

  @CrossMacro
  def testSummonedDefinitionsMovedIntoBodies: Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSummonedDefinitionsMovedIntoBodies)

  @CrossMacro
  def testArgumentLambdasMovedIntoBodies(
      inDef: Int => Int,
      inCachedLazy: Int => Int,
      inLambda: Int => Int,
      inLazy: Int => Int,
      inQuotedLambda: Int => Int,
      inQuotedDef: Int => Int
  ): Data = CrossMacroBundle[ExprsEdgeCasesFixturesBundle](
    _.testArgumentLambdasMovedIntoBodies(inDef, inCachedLazy, inLambda, inLazy, inQuotedLambda, inQuotedDef)
  )

  @CrossMacro
  def testSummonedDefinitionsSplicedIntoQuotedBodies: Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSummonedDefinitionsSplicedIntoQuotedBodies)

  @CrossMacro
  def testImplicitDefinitions: Data = CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testImplicitDefinitions)

  @CrossMacro
  def testImplicitDefinitionsWithParameters: Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testImplicitDefinitionsWithParameters)

  @CrossMacro
  def testImplicitDefinitionsWithHigherKindsAndBounds: Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testImplicitDefinitionsWithHigherKindsAndBounds)

  @CrossMacro
  def testImplicitDefinitionsInCache: Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testImplicitDefinitionsInCache)

  @CrossMacro
  def testAsImplicitRejectsOtherBuilders: Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testAsImplicitRejectsOtherBuilders)

  @CrossMacro
  def testExprValueInt(expr: Int): Data = CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testExprValueInt(expr))

  @CrossMacro
  def testExprValueString(expr: String): Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testExprValueString(expr))

  @CrossMacro
  def testSemiEvalOutcome[A](expr: A): Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSemiEvalOutcome[A](expr))

  @CrossMacro
  def testSemiEvalApply[F](function: F, args: Any*): Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSemiEvalApply[F](function, args))

  @CrossMacro
  def testSemiEvalPartialFunction[F](pf: F, matching: Any, notMatching: Any): Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSemiEvalPartialFunction[F](pf, matching, notMatching))

  @CrossMacro
  def testSemiEvalDefaultValues[A]: Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSemiEvalDefaultValues[A])

  @CrossMacro
  def testSemiEvalApplication(f: Int => String, a: Int): Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSemiEvalApplication(f, a))

  @CrossMacro
  def testSemiEvalWithOverride[A](mode: String, expr: A): Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSemiEvalWithOverride[A](mode, expr))

  @CrossMacro
  def testSemiQuoteBuiltInsAndStructures: Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSemiQuoteBuiltInsAndStructures)

  @CrossMacro
  def testSemiQuoteWithFailingOverride: Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSemiQuoteWithFailingOverride)

  @CrossMacro
  def testBuiltInCodecEdgeCases: Data = CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testBuiltInCodecEdgeCases)

  @CrossMacro
  def testDataCodecRoundtrips: Data = CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testDataCodecRoundtrips)

  @CrossMacro
  def testExprCodecDerivedAtRuntime[A](expr: A): Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testExprCodecDerivedAtRuntime[A](expr))

  @CrossMacro
  def testSemiQuoteRoundTripAtRuntime[A](expr: A): Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSemiQuoteRoundTripAtRuntime[A](expr))

  @CrossMacro
  def testSingletonOfAtRuntime[A]: Data = CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testSingletonOfAtRuntime[A])

  @CrossMacro
  def testVarArgsConversions[A](args: A*): Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testVarArgsConversions[A](args))

  @CrossMacro
  def testFreshNames[A](expr: A): Data = CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testFreshNames[A](expr))

  @CrossMacro
  def testMatchCaseEqValueAgainst[A](expr: A, expected: A): String =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testMatchCaseEqValueAgainst[A](expr, expected))

  @CrossMacro
  def testMatchCaseTypeTestMatch[A, B](expr: A): String =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testMatchCaseTypeTestMatch[A, B](expr))

  @CrossMacro
  def testDirectStyleWithoutRunSafe: Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testDirectStyleWithoutRunSafe)

  @CrossMacro
  def testValDefsEvaluationCount(kind: String, effect: Int, useIt: Boolean): Int =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testValDefsEvaluationCount(kind, effect, useIt))

  @CrossMacro
  def testValDefsSamePrefixDoNotClash: Int =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testValDefsSamePrefixDoNotClash)

  @CrossMacro
  def testValDefBuilderRecursiveDef(n: Int): Int =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testValDefBuilderRecursiveDef(n))

  @CrossMacro
  def testValDefBuilderMixedTypes: String =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testValDefBuilderMixedTypes)

  @CrossMacro
  def testValDefsCacheMutualRecursion(n: Int): Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testValDefsCacheMutualRecursion(n))

  @CrossMacro
  def testUnreferencedCachedDefinitions(n: Int): Data =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testUnreferencedCachedDefinitions(n))

  @CrossMacro
  def testValDefsCacheMLocal: Data = CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testValDefsCacheMLocal)

  @CrossMacro
  def testLambdaBuilderMixedTypes: String =
    CrossMacroBundle[ExprsEdgeCasesFixturesBundle](_.testLambdaBuilderMixedTypes)
}
