package hearth
package typed

import hearth.data.Data

object ExprsFixtures extends ExprsFixturesVersionSpecific {

  @CrossMacro
  def testExprPrinters[A](expr: A): Data = CrossMacroBundle[ExprsFixturesImpl](_.testExprPrinters[A](expr))

  @CrossMacro
  def testExprSummoning[A]: Data = CrossMacroBundle[ExprsFixturesImpl](_.testExprSummoning[A])

  @CrossMacro
  def testExprSummoningIgnoring[A, Companion](ignoredNames: String*): Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testExprSummoningIgnoring[A, Companion](ignoredNames))

  @CrossMacro
  def testExprUpcasting[A, B](expr: A): Data = CrossMacroBundle[ExprsFixturesImpl](_.testExprUpcasting[A, B](expr))

  @CrossMacro
  def testSuppressUnused[A](expr: A): Unit = CrossMacroBundle[ExprsFixturesImpl](_.testSuppressUnused[A](expr))

  @CrossMacro
  def testSemiEval[A](expr: A): Data = CrossMacroBundle[ExprsFixturesImpl](_.testSemiEval[A](expr))

  @CrossMacro
  def testSummonViaUntypedRoundtrip[A]: Data = CrossMacroBundle[ExprsFixturesImpl](_.testSummonViaUntypedRoundtrip[A])

  @CrossMacro
  def testVarArgs[A](exprs: A*): Data = CrossMacroBundle[ExprsFixturesImpl](_.testVarArgs[A](exprs))

  @CrossMacro
  def testVarArgsElements[A](exprs: A*): Data = CrossMacroBundle[ExprsFixturesImpl](_.testVarArgsElements[A](exprs))

  @CrossMacro
  def testMatchCaseTypeMatch[A](expr: A): Data = CrossMacroBundle[ExprsFixturesImpl](_.testMatchCaseTypeMatch[A](expr))

  @CrossMacro
  def testMatchOnWithNestedQuote[A](expr: A, suffix: String): String =
    CrossMacroBundle[ExprsFixturesImpl](_.testMatchOnWithNestedQuote[A](expr, suffix))

  @CrossMacro
  def testMatchCaseEqValue[A](expr: A): Data = CrossMacroBundle[ExprsFixturesImpl](_.testMatchCaseEqValue[A](expr))

  @CrossMacro
  def testMatchCaseEqValueSingleton[A]: Data = CrossMacroBundle[ExprsFixturesImpl](_.testMatchCaseEqValueSingleton[A])

  @CrossMacro
  def testChildrenSingletonOf[A]: Data = CrossMacroBundle[ExprsFixturesImpl](_.testChildrenSingletonOf[A])

  @CrossMacro
  def testSingletonOfTypes[A]: Data = CrossMacroBundle[ExprsFixturesImpl](_.testSingletonOfTypes[A])

  @CrossMacro
  def testChildrenSingletonOfTypes[A]: Data = CrossMacroBundle[ExprsFixturesImpl](_.testChildrenSingletonOfTypes[A])

  @CrossMacro
  def testSingletonOfExpr[A]: A = CrossMacroBundle[ExprsFixturesImpl](_.testSingletonOfExpr[A])

  @CrossMacro
  def testMatchCaseEqValuePartition[A, B](expr: A): B =
    CrossMacroBundle[ExprsFixturesImpl](_.testMatchCaseEqValuePartition[A, B](expr))

  @CrossMacro
  def testMatchCaseEqValueDirectStyle[A, B](expr: A): B =
    CrossMacroBundle[ExprsFixturesImpl](_.testMatchCaseEqValueDirectStyle[A, B](expr))

  @CrossMacro
  def testMatchCasePartition[A, B](expr: A): B =
    CrossMacroBundle[ExprsFixturesImpl](_.testMatchCasePartition[A, B](expr))

  @CrossMacro
  def testMatchCaseTraverse[A, B](expr: A): B = CrossMacroBundle[ExprsFixturesImpl](_.testMatchCaseTraverse[A, B](expr))

  @CrossMacro
  def testValDefsCreateAndUse: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefsCreateAndUse)

  @CrossMacro
  def testLazyValHoldersReading40(member: Int): Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testLazyValHoldersReading40(member))

  @CrossMacro
  def testLazyValHoldersAroundStrictVals40: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testLazyValHoldersAroundStrictVals40)

  @CrossMacro
  def testLazyValHoldersAroundStrictVals300: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testLazyValHoldersAroundStrictVals300)

  @CrossMacro
  def testLazyValHolders10: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLazyValHolders10)

  @CrossMacro
  def testLazyValHolders40: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLazyValHolders40)

  @CrossMacro
  def testLazyValHolders300: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLazyValHolders300)

  @CrossMacro
  def testLazyValHoldersInLambda40: () => Int = CrossMacroBundle[ExprsFixturesImpl](_.testLazyValHoldersInLambda40)

  @CrossMacro
  def testLambdaInsideValInsideQuotedLambda: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testLambdaInsideValInsideQuotedLambda)

  @CrossMacro
  def testNestedValDefsInsideLambdaBuilder: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testNestedValDefsInsideLambdaBuilder)

  @CrossMacro
  def testValDefsInsideSpliceOfQuotedLambda: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefsInsideSpliceOfQuotedLambda)

  @CrossMacro
  def testMatchCaseChainInsideSpliceOfQuotedLambda: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testMatchCaseChainInsideSpliceOfQuotedLambda)

  @CrossMacro
  def testQuotedLambdaWithValDefsInsideLambdaBuilder: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testQuotedLambdaWithValDefsInsideLambdaBuilder)

  @CrossMacro
  def testLambdaBuilderWithValDefsInsideSpliceOfQuotedLambda: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderWithValDefsInsideSpliceOfQuotedLambda)

  @CrossMacro
  def testValDefsNextToQuotedValsInsideSpliceOfQuotedLambda: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefsNextToQuotedValsInsideSpliceOfQuotedLambda)

  @CrossMacro
  def testValDefsNextToQuotedValsInsideLambdaBuilder: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefsNextToQuotedValsInsideLambdaBuilder)

  @CrossMacro
  def testVarOfLiteralTypeFromCodec: Data = CrossMacroBundle[ExprsFixturesImpl](_.testVarOfLiteralTypeFromCodec)

  @CrossMacro
  def testLambdasReturningType[A](value: A): Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testLambdasReturningType[A](value))

  @CrossMacro
  def testValDefsOfType[A, B](value: A, widened: B): Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefsOfType[A, B](value, widened))

  @CrossMacro
  def testValDefsInsideQuotedLambda: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefsInsideQuotedLambda)

  @CrossMacro
  def testValDefsVarInWhileLoop: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefsVarInWhileLoop)

  @CrossMacro
  def testValDefsPartitionAndClose[A, B](expr: A): B =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefsPartitionAndClose[A, B](expr))

  @CrossMacro
  def testValDefsTraverseAndClose[A, B](expr: A): B =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefsTraverseAndClose[A, B](expr))

  @CrossMacro
  def testValDefsMap2DoesNotDoubleCreate: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefsMap2DoesNotDoubleCreate)

  @CrossMacro
  def testValDefBuilderCreateAndUse: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderCreateAndUse)

  @CrossMacro
  def testValDefBuilderPartitionAndClose[A, B](expr: A): B =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderPartitionAndClose[A, B](expr))

  @CrossMacro
  def testValDefBuilderTraverseAndClose[A, B](expr: A): B =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderTraverseAndClose[A, B](expr))

  @CrossMacro
  def testValDefBuilderBuildCachedAndUse: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderBuildCachedAndUse)

  @CrossMacro
  def testValDefBuilderBuildCachedVarGetterSetter: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderBuildCachedVarGetterSetter)

  @CrossMacro
  def testLambdaBuilderOfNAndBuild: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOfNAndBuild)

  @CrossMacro
  def testLambdaBuilderBuildWith: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderBuildWith)

  @CrossMacro
  def testLambdaBuilderPartition[A](expr: A): Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderPartition[A](expr))

  @CrossMacro
  def testLambdaBuilderTraverse[A](expr: A): Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderTraverse[A](expr))

  @CrossMacro
  def testLambdaBuilderOf1ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf1ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf2ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf2ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf3ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf3ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf4ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf4ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf5ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf5ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf6ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf6ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf7ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf7ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf8ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf8ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf9ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf9ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf10ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf10ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf11ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf11ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf12ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf12ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf13ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf13ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf14ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf14ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf15ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf15ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf16ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf16ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf17ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf17ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf18ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf18ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf19ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf19ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf20ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf20ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf21ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf21ScopeIssue)

  @CrossMacro
  def testLambdaBuilderOf22ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderOf22ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfValScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfValScopeIssue)

  @CrossMacro
  def testValDefBuilderOfVarScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfVarScopeIssue)

  @CrossMacro
  def testValDefBuilderOfLazyScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfLazyScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef0ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef0ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef1ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef1ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef2ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef2ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef3ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef3ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef4ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef4ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef5ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef5ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef6ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef6ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef7ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef7ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef8ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef8ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef9ScopeIssue: Data = CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef9ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef10ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef10ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef11ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef11ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef12ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef12ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef13ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef13ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef14ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef14ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef15ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef15ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef16ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef16ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef17ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef17ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef18ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef18ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef19ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef19ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef20ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef20ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef21ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef21ScopeIssue)

  @CrossMacro
  def testValDefBuilderOfDef22ScopeIssue: Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderOfDef22ScopeIssue)

  @CrossMacro
  def testMatchCaseDirectStyle[A, B](expr: A): B =
    CrossMacroBundle[ExprsFixturesImpl](_.testMatchCaseDirectStyle[A, B](expr))

  @CrossMacro
  def testValDefsDirectStyleAndClose[A, B](expr: A): B =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefsDirectStyleAndClose[A, B](expr))

  @CrossMacro
  def testValDefBuilderDirectStyleAndClose[A, B](expr: A): B =
    CrossMacroBundle[ExprsFixturesImpl](_.testValDefBuilderDirectStyleAndClose[A, B](expr))

  @CrossMacro
  def testMatchCaseDirectStyleScope[A, B](expr: A): B =
    CrossMacroBundle[ExprsFixturesImpl](_.testMatchCaseDirectStyleScope[A, B](expr))

  @CrossMacro
  def testDirectStyleScopeInsideSplice[A](expr: A): Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testDirectStyleScopeInsideSplice[A](expr))

  @CrossMacro
  def testLambdaBuilderDirectStyle[A](expr: A): Data =
    CrossMacroBundle[ExprsFixturesImpl](_.testLambdaBuilderDirectStyle[A](expr))

  @CrossMacro
  def testBidirectionalCodecs: Data = CrossMacroBundle[ExprsFixturesImpl](_.testBidirectionalCodecs)

  @CrossMacro
  def testVersionCodecsRoundtrip: Data = CrossMacroBundle[ExprsFixturesImpl](_.testVersionCodecsRoundtrip)

  // Called with Scala 3 enums, so only by Scala 3 tests.
  @CrossMacro
  def testEnumDispatch[From, To](from: From): To =
    CrossMacroBundle[ExprsFixturesImpl](_.testEnumDispatch[From, To](from))
}
