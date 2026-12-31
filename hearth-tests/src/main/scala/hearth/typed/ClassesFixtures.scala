package hearth
package typed

import hearth.data.Data

object ClassesFixtures extends ClassesFixturesVersionSpecific {

  @CrossMacro
  def testClass[A](excluding: String*): Data = CrossMacroBundle[ClassesFixturesImpl](_.testClass[A](excluding))

  @CrossMacro
  def testCaseClassConstructAndParConstruct[A]: String =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassConstructAndParConstruct[A])

  @CrossMacro
  def testSingletonExpr[A]: String = CrossMacroBundle[ClassesFixturesImpl](_.testSingletonExpr[A])

  @CrossMacro
  def testCaseClassCaseFieldValuesAt[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassCaseFieldValuesAt[A](expr))

  @CrossMacro
  def testCaseFieldAndConstructorArgumentFlags[A]: Data =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseFieldAndConstructorArgumentFlags[A])

  @CrossMacro
  def testCaseClassCaseFieldNamesInOrder[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassCaseFieldNamesInOrder[A](expr))

  @CrossMacro
  def testCaseClassAllCaseFieldNamesInOrder[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassAllCaseFieldNamesInOrder[A](expr))

  @CrossMacro
  def testCaseClassCaseFieldValuesAtCallSite[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassCaseFieldValuesAtCallSite[A](expr))

  @CrossMacro
  def testCaseClassCaseFieldValuesAtEverywhere[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassCaseFieldValuesAtEverywhere[A](expr))

  @CrossMacro
  def testCaseClassCaseFieldValuesAtAnywhere[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassCaseFieldValuesAtAnywhere[A](expr))

  @CrossMacro
  def testCaseClassCopyMethod[A]: Data = CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassCopyMethod[A])

  @CrossMacro
  def testCaseClassCopyRoundTrip[A](instance: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassCopyRoundTrip[A](instance))

  @CrossMacro
  def testEnumParMatchOnNestedQuote[A](expr: A, suffix: String): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumParMatchOnNestedQuote[A](expr, suffix))

  @CrossMacro
  def testEnumMatchOnWithTypedHelper[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnWithTypedHelper[A](expr))

  @CrossMacro
  def testEnumMatchOnAndParMatchOn[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnAndParMatchOn[A](expr))

  @CrossMacro
  def testDependentEnumDiagnostic[A]: String = CrossMacroBundle[ClassesFixturesImpl](_.testDependentEnumDiagnostic[A])

  @CrossMacro
  def testEnumParseDiagnostic[A]: String = CrossMacroBundle[ClassesFixturesImpl](_.testEnumParseDiagnostic[A])

  @CrossMacro
  def testCaseClassDefaultValues[A]: String = CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassDefaultValues[A])

  @CrossMacro
  def testNamedTupleConstructAndFields[A]: String =
    CrossMacroBundle[ClassesFixturesImpl](_.testNamedTupleConstructAndFields[A])

  @CrossMacro
  def testCaseClassConstructRoundTrip[A]: String =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassConstructRoundTrip[A])

  @CrossMacro
  def testVarargCaseClassConstruct[A](expected: A): Data =
    CrossMacroBundle[ClassesFixturesImpl](_.testVarargCaseClassConstruct[A](expected))

  @CrossMacro
  def testCaseClassRebuild[A](expected: A): Data =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassRebuild[A](expected))

  @CrossMacro
  def testNamedTupleRebuild[A](expected: A): Data =
    CrossMacroBundle[ClassesFixturesImpl](_.testNamedTupleRebuild[A](expected))

  @CrossMacro
  def testSingletonRoundTrip[A]: String = CrossMacroBundle[ClassesFixturesImpl](_.testSingletonRoundTrip[A])

  @CrossMacro
  def testJavaBeanConstructRoundTrip[A]: String =
    CrossMacroBundle[ClassesFixturesImpl](_.testJavaBeanConstructRoundTrip[A])

  @CrossMacro
  def testNamedTupleConstructRoundTrip[A]: String =
    CrossMacroBundle[ClassesFixturesImpl](_.testNamedTupleConstructRoundTrip[A])

  @CrossMacro
  def testJavaBeanConstructWithSettersAndParConstructWithSetters[A]: String =
    CrossMacroBundle[ClassesFixturesImpl](_.testJavaBeanConstructWithSettersAndParConstructWithSetters[A])

  @CrossMacro
  def testClassViewParseReasons[A]: Data = CrossMacroBundle[ClassesFixturesImpl](_.testClassViewParseReasons[A])

  @CrossMacro
  def testClassViewKind[A]: String = CrossMacroBundle[ClassesFixturesImpl](_.testClassViewKind[A])

  @CrossMacro
  def testClassMethodOverloads[A](name: String): Data =
    CrossMacroBundle[ClassesFixturesImpl](_.testClassMethodOverloads[A](name))

  @CrossMacro
  def testCaseClassSummary[A]: Data = CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassSummary[A])

  @CrossMacro
  def testCaseClassRuntimeRoundTrip[A]: String =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassRuntimeRoundTrip[A])

  @CrossMacro
  def testCaseClassConstructVisibility[A]: Data =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassConstructVisibility[A])

  @CrossMacro
  def testCaseClassConstructErrorAggregation[A]: Data =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassConstructErrorAggregation[A])

  @CrossMacro
  def testEnumChildren[A]: Data = CrossMacroBundle[ClassesFixturesImpl](_.testEnumChildren[A])

  @CrossMacro
  def testChildrenInOrder[A]: Data = CrossMacroBundle[ClassesFixturesImpl](_.testChildrenInOrder[A])

  @CrossMacro
  def testEnumMatchOnRuntime[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnRuntime[A](expr))

  @CrossMacro
  def testCaseClassDefaultValuesAtRuntime[A]: String =
    CrossMacroBundle[ClassesFixturesImpl](_.testCaseClassDefaultValuesAtRuntime[A])

  @CrossMacro
  def testEnumChildrenSingletonsRoundTrip[A]: String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumChildrenSingletonsRoundTrip[A])

  @CrossMacro
  def testEnumMatchOnWithRemainders[A](expr: A, skipUnsupported: Boolean): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnWithRemainders[A](expr, skipUnsupported))

  @CrossMacro
  def testEnumMatchOnFailureInMio[A](expr: A): Data =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnFailureInMio[A](expr))

  @CrossMacro
  def testEnumCasesGrouping[A]: Data = CrossMacroBundle[ClassesFixturesImpl](_.testEnumCasesGrouping[A])

  @CrossMacro
  def testEnumCasesWithImpossibleGroups[A]: String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumCasesWithImpossibleGroups[A])

  @CrossMacro
  def testMatchCaseAnyOf(value: Int, stable: Int, compared: Int): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testMatchCaseAnyOf(value, stable, compared))

  @CrossMacro
  def testEnumCases[A]: Data = CrossMacroBundle[ClassesFixturesImpl](_.testEnumCases[A])

  @CrossMacro
  def testEnumCaseOf[A, B]: Data = CrossMacroBundle[ClassesFixturesImpl](_.testEnumCaseOf[A, B])

  @CrossMacro
  def testEnumMatchOnWithInstances[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnWithInstances[A](expr))

  @CrossMacro
  def testEnumMatchOnWithCasesFor[A, First, Second](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnWithCasesFor[A, First, Second](expr))

  @CrossMacro
  def testEnumMatchOnWithGroups[A, Common](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnWithGroups[A, Common](expr))

  @CrossMacro
  def testEnumParMatchCases[A](expr: A): Any = CrossMacroBundle[ClassesFixturesImpl](_.testEnumParMatchCases[A](expr))

  @CrossMacro
  def testEnumMatchOnWithUnionInstance[A, Common](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnWithUnionInstance[A, Common](expr))

  @CrossMacro
  def testEnumMatchOnWithAlternatingGroups[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnWithAlternatingGroups[A](expr))

  @CrossMacro
  def testEnumMatchedValueNames[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchedValueNames[A](expr))

  @CrossMacro
  def testEnumMatchOnAsChild[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnAsChild[A](expr))

  @CrossMacro
  def testJavaBeanSummary[A]: Data = CrossMacroBundle[ClassesFixturesImpl](_.testJavaBeanSummary[A])

  @CrossMacro
  def testJavaBeanConstructWithoutSettersRoundTrip[A]: String =
    CrossMacroBundle[ClassesFixturesImpl](_.testJavaBeanConstructWithoutSettersRoundTrip[A])

  @CrossMacro
  def testJavaBeanConstructVisibility[A]: Data =
    CrossMacroBundle[ClassesFixturesImpl](_.testJavaBeanConstructVisibility[A])

  @CrossMacro
  def testJavaBeanSetterErrorAggregation[A]: Data =
    CrossMacroBundle[ClassesFixturesImpl](_.testJavaBeanSetterErrorAggregation[A])

  // TODO type args from Scala 3
  @CrossMacro
  def testEnumMatchOnFieldsRuntime[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnFieldsRuntime[A](expr))

  // TODO type args from Scala 3
  @CrossMacro
  def testEnumMatchOnLeavesRuntime[A](expr: A): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testEnumMatchOnLeavesRuntime[A](expr))

  @CrossMacro
  def testFieldsOfNestedCons[A](list: Any): String =
    CrossMacroBundle[ClassesFixturesImpl](_.testFieldsOfNestedCons[A](list))

  @CrossMacro
  def testSubtypesAreTheSameEachTime[A]: Boolean =
    CrossMacroBundle[ClassesFixturesImpl](_.testSubtypesAreTheSameEachTime[A])

  // Whitebox, so that Scala 3 expands it while typing a val with an inferred type, e.g. in the companion of the class.
  @CrossMacro
  def testCaseClassCaseFieldNames[A]: String =
    CrossMacroBundle[ClassesFixturesImpl].whitebox(_.testCaseClassCaseFieldNames[A])
}
