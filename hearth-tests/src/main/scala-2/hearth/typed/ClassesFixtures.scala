package hearth
package typed

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class ClassesFixtures(val c: blackbox.Context) extends MacroCommonsScala2 with ClassesFixturesImpl {

  def testClassImpl[A: c.WeakTypeTag](excluding: c.Expr[String]*): c.Expr[Data] = testClass[A](excluding)

  def testCaseClassConstructAndParConstructImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testCaseClassConstructAndParConstruct[A]

  def testSingletonExprImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testSingletonExpr[A]

  def testCaseClassCaseFieldValuesAtImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testCaseClassCaseFieldValuesAt[A](expr)

  def testCaseClassCaseFieldNamesInOrderImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testCaseClassCaseFieldNamesInOrder[A](expr)

  def testCaseClassCaseFieldNamesImpl[A: c.WeakTypeTag]: c.Expr[String] = testCaseClassCaseFieldNames[A]

  def testCaseFieldAndConstructorArgumentFlagsImpl[A: c.WeakTypeTag]: c.Expr[Data] =
    testCaseFieldAndConstructorArgumentFlags[A]

  def testCaseClassAllCaseFieldNamesInOrderImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testCaseClassAllCaseFieldNamesInOrder[A](expr)

  def testCaseClassCaseFieldValuesAtCallSiteImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testCaseClassCaseFieldValuesAtCallSite[A](expr)

  def testCaseClassCaseFieldValuesAtEverywhereImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testCaseClassCaseFieldValuesAtEverywhere[A](expr)

  def testCaseClassCaseFieldValuesAtAnywhereImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testCaseClassCaseFieldValuesAtAnywhere[A](expr)

  def testCaseClassCopyMethodImpl[A: c.WeakTypeTag]: c.Expr[Data] =
    testCaseClassCopyMethod[A]

  def testCaseClassCopyRoundTripImpl[A: c.WeakTypeTag](instance: c.Expr[A]): c.Expr[String] =
    testCaseClassCopyRoundTrip[A](instance)

  def testEnumParMatchOnNestedQuoteImpl[A: c.WeakTypeTag](expr: c.Expr[A], suffix: c.Expr[String]): c.Expr[String] =
    testEnumParMatchOnNestedQuote[A](expr, suffix)

  def testEnumMatchOnWithTypedHelperImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testEnumMatchOnWithTypedHelper[A](expr)
  def testEnumMatchOnAndParMatchOnImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testEnumMatchOnAndParMatchOn[A](expr)

  def testDependentEnumDiagnosticImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testDependentEnumDiagnostic[A]

  def testEnumParseDiagnosticImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testEnumParseDiagnostic[A]

  def testCaseClassDefaultValuesImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testCaseClassDefaultValues[A]

  def testNamedTupleConstructAndFieldsImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testNamedTupleConstructAndFields[A]

  def testCaseClassConstructRoundTripImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testCaseClassConstructRoundTrip[A]

  def testVarargCaseClassConstructImpl[A: c.WeakTypeTag](expected: c.Expr[A]): c.Expr[Data] =
    testVarargCaseClassConstruct[A](expected)

  def testCaseClassRebuildImpl[A: c.WeakTypeTag](expected: c.Expr[A]): c.Expr[Data] =
    testCaseClassRebuild[A](expected)

  def testNamedTupleRebuildImpl[A: c.WeakTypeTag](expected: c.Expr[A]): c.Expr[Data] =
    testNamedTupleRebuild[A](expected)

  def testSingletonRoundTripImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testSingletonRoundTrip[A]

  def testJavaBeanConstructRoundTripImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testJavaBeanConstructRoundTrip[A]

  def testNamedTupleConstructRoundTripImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testNamedTupleConstructRoundTrip[A]

  def testJavaBeanConstructWithSettersAndParConstructWithSettersImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testJavaBeanConstructWithSettersAndParConstructWithSetters[A]

  def testClassViewParseReasonsImpl[A: c.WeakTypeTag]: c.Expr[Data] =
    testClassViewParseReasons[A]

  def testClassViewKindImpl[A: c.WeakTypeTag]: c.Expr[String] = testClassViewKind[A]

  def testClassMethodOverloadsImpl[A: c.WeakTypeTag](name: c.Expr[String]): c.Expr[Data] =
    testClassMethodOverloads[A](name)

  def testCaseClassSummaryImpl[A: c.WeakTypeTag]: c.Expr[Data] = testCaseClassSummary[A]

  def testCaseClassRuntimeRoundTripImpl[A: c.WeakTypeTag]: c.Expr[String] = testCaseClassRuntimeRoundTrip[A]

  def testCaseClassConstructVisibilityImpl[A: c.WeakTypeTag]: c.Expr[Data] = testCaseClassConstructVisibility[A]

  def testCaseClassConstructErrorAggregationImpl[A: c.WeakTypeTag]: c.Expr[Data] =
    testCaseClassConstructErrorAggregation[A]

  def testEnumChildrenImpl[A: c.WeakTypeTag]: c.Expr[Data] = testEnumChildren[A]
  def testChildrenInOrderImpl[A: c.WeakTypeTag]: c.Expr[Data] = testChildrenInOrder[A]

  def testEnumMatchOnRuntimeImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] = testEnumMatchOnRuntime[A](expr)

  def testEnumMatchOnFieldsRuntimeImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testEnumMatchOnFieldsRuntime(expr)

  def testEnumMatchOnLeavesRuntimeImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testEnumMatchOnLeavesRuntime(expr)

  def testFieldsOfNestedConsImpl[A: c.WeakTypeTag](list: c.Expr[Any]): c.Expr[String] = testFieldsOfNestedCons[A](list)

  def testSubtypesAreTheSameEachTimeImpl[A: c.WeakTypeTag]: c.Expr[Boolean] = testSubtypesAreTheSameEachTime[A]

  def testCaseClassDefaultValuesAtRuntimeImpl[A: c.WeakTypeTag]: c.Expr[String] = testCaseClassDefaultValuesAtRuntime[A]

  def testEnumChildrenSingletonsRoundTripImpl[A: c.WeakTypeTag]: c.Expr[String] = testEnumChildrenSingletonsRoundTrip[A]

  def testEnumMatchOnWithRemaindersImpl[A: c.WeakTypeTag](
      expr: c.Expr[A],
      skipUnsupported: c.Expr[Boolean]
  ): c.Expr[String] = testEnumMatchOnWithRemainders[A](expr, skipUnsupported)

  def testEnumMatchOnFailureInMioImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testEnumMatchOnFailureInMio[A](expr)

  def testEnumCasesGroupingImpl[A: c.WeakTypeTag]: c.Expr[Data] = testEnumCasesGrouping[A]

  def testEnumCasesWithImpossibleGroupsImpl[A: c.WeakTypeTag]: c.Expr[String] = testEnumCasesWithImpossibleGroups[A]

  def testMatchCaseAnyOfImpl(value: c.Expr[Int], stable: c.Expr[Int], compared: c.Expr[Int]): c.Expr[String] =
    testMatchCaseAnyOf(value, stable, compared)

  def testEnumCasesImpl[A: c.WeakTypeTag]: c.Expr[Data] = testEnumCases[A]

  def testEnumCaseOfImpl[A: c.WeakTypeTag, B: c.WeakTypeTag]: c.Expr[Data] = testEnumCaseOf[A, B]

  def testEnumMatchOnWithInstancesImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testEnumMatchOnWithInstances[A](expr)

  def testEnumMatchOnWithCasesForImpl[A: c.WeakTypeTag, First: c.WeakTypeTag, Second: c.WeakTypeTag](
      expr: c.Expr[A]
  ): c.Expr[String] = testEnumMatchOnWithCasesFor[A, First, Second](expr)

  def testEnumMatchOnWithGroupsImpl[A: c.WeakTypeTag, Common: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testEnumMatchOnWithGroups[A, Common](expr)

  def testEnumParMatchCasesImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Any] = testEnumParMatchCases[A](expr)

  def testEnumMatchOnWithUnionInstanceImpl[A: c.WeakTypeTag, Common: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testEnumMatchOnWithUnionInstance[A, Common](expr)

  def testEnumMatchOnWithAlternatingGroupsImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testEnumMatchOnWithAlternatingGroups[A](expr)

  def testEnumMatchedValueNamesImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] =
    testEnumMatchedValueNames[A](expr)

  def testEnumMatchOnAsChildImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[String] = testEnumMatchOnAsChild[A](expr)

  def testJavaBeanSummaryImpl[A: c.WeakTypeTag]: c.Expr[Data] = testJavaBeanSummary[A]

  def testJavaBeanConstructWithoutSettersRoundTripImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testJavaBeanConstructWithoutSettersRoundTrip[A]

  def testJavaBeanConstructVisibilityImpl[A: c.WeakTypeTag]: c.Expr[Data] = testJavaBeanConstructVisibility[A]

  def testJavaBeanSetterErrorAggregationImpl[A: c.WeakTypeTag]: c.Expr[Data] = testJavaBeanSetterErrorAggregation[A]
}

object ClassesFixtures {

  def testClass[A](excluding: String*): Data = macro ClassesFixtures.testClassImpl[A]

  def testCaseClassConstructAndParConstruct[A]: String =
    macro ClassesFixtures.testCaseClassConstructAndParConstructImpl[A]

  def testSingletonExpr[A]: String =
    macro ClassesFixtures.testSingletonExprImpl[A]

  def testCaseClassCaseFieldValuesAt[A](expr: A): String = macro ClassesFixtures.testCaseClassCaseFieldValuesAtImpl[A]

  def testCaseClassCaseFieldNames[A]: String = macro ClassesFixtures.testCaseClassCaseFieldNamesImpl[A]

  def testCaseFieldAndConstructorArgumentFlags[A]: Data =
    macro ClassesFixtures.testCaseFieldAndConstructorArgumentFlagsImpl[A]

  def testCaseClassCaseFieldNamesInOrder[A](expr: A): String =
    macro ClassesFixtures.testCaseClassCaseFieldNamesInOrderImpl[A]

  def testCaseClassAllCaseFieldNamesInOrder[A](expr: A): String =
    macro ClassesFixtures.testCaseClassAllCaseFieldNamesInOrderImpl[A]

  def testCaseClassCaseFieldValuesAtCallSite[A](expr: A): String =
    macro ClassesFixtures.testCaseClassCaseFieldValuesAtCallSiteImpl[A]

  def testCaseClassCaseFieldValuesAtEverywhere[A](expr: A): String =
    macro ClassesFixtures.testCaseClassCaseFieldValuesAtEverywhereImpl[A]

  def testCaseClassCaseFieldValuesAtAnywhere[A](expr: A): String =
    macro ClassesFixtures.testCaseClassCaseFieldValuesAtAnywhereImpl[A]

  def testCaseClassCopyMethod[A]: Data = macro ClassesFixtures.testCaseClassCopyMethodImpl[A]

  def testCaseClassCopyRoundTrip[A](instance: A): String =
    macro ClassesFixtures.testCaseClassCopyRoundTripImpl[A]

  def testEnumParMatchOnNestedQuote[A](expr: A, suffix: String): String =
    macro ClassesFixtures.testEnumParMatchOnNestedQuoteImpl[A]

  def testEnumMatchOnWithTypedHelper[A](expr: A): String = macro ClassesFixtures.testEnumMatchOnWithTypedHelperImpl[A]
  def testEnumMatchOnAndParMatchOn[A](expr: A): String = macro ClassesFixtures.testEnumMatchOnAndParMatchOnImpl[A]

  def testDependentEnumDiagnostic[A]: String =
    macro ClassesFixtures.testDependentEnumDiagnosticImpl[A]

  def testEnumParseDiagnostic[A]: String =
    macro ClassesFixtures.testEnumParseDiagnosticImpl[A]

  def testCaseClassDefaultValues[A]: String =
    macro ClassesFixtures.testCaseClassDefaultValuesImpl[A]

  def testNamedTupleConstructAndFields[A]: String =
    macro ClassesFixtures.testNamedTupleConstructAndFieldsImpl[A]

  def testCaseClassConstructRoundTrip[A]: String =
    macro ClassesFixtures.testCaseClassConstructRoundTripImpl[A]

  def testVarargCaseClassConstruct[A](expected: A): Data =
    macro ClassesFixtures.testVarargCaseClassConstructImpl[A]

  def testCaseClassRebuild[A](expected: A): Data = macro ClassesFixtures.testCaseClassRebuildImpl[A]

  def testNamedTupleRebuild[A](expected: A): Data = macro ClassesFixtures.testNamedTupleRebuildImpl[A]

  def testSingletonRoundTrip[A]: String =
    macro ClassesFixtures.testSingletonRoundTripImpl[A]

  def testJavaBeanConstructRoundTrip[A]: String =
    macro ClassesFixtures.testJavaBeanConstructRoundTripImpl[A]

  def testNamedTupleConstructRoundTrip[A]: String =
    macro ClassesFixtures.testNamedTupleConstructRoundTripImpl[A]

  def testJavaBeanConstructWithSettersAndParConstructWithSetters[A]: String =
    macro ClassesFixtures.testJavaBeanConstructWithSettersAndParConstructWithSettersImpl[A]

  def testClassViewParseReasons[A]: Data =
    macro ClassesFixtures.testClassViewParseReasonsImpl[A]

  def testClassViewKind[A]: String = macro ClassesFixtures.testClassViewKindImpl[A]

  def testClassMethodOverloads[A](name: String): Data = macro ClassesFixtures.testClassMethodOverloadsImpl[A]

  def testCaseClassSummary[A]: Data = macro ClassesFixtures.testCaseClassSummaryImpl[A]

  def testCaseClassRuntimeRoundTrip[A]: String = macro ClassesFixtures.testCaseClassRuntimeRoundTripImpl[A]

  def testCaseClassConstructVisibility[A]: Data = macro ClassesFixtures.testCaseClassConstructVisibilityImpl[A]

  def testCaseClassConstructErrorAggregation[A]: Data =
    macro ClassesFixtures.testCaseClassConstructErrorAggregationImpl[A]

  def testEnumChildren[A]: Data = macro ClassesFixtures.testEnumChildrenImpl[A]
  def testChildrenInOrder[A]: Data = macro ClassesFixtures.testChildrenInOrderImpl[A]

  def testEnumMatchOnRuntime[A](expr: A): String = macro ClassesFixtures.testEnumMatchOnRuntimeImpl[A]

  def testCaseClassDefaultValuesAtRuntime[A]: String = macro ClassesFixtures.testCaseClassDefaultValuesAtRuntimeImpl[A]

  def testEnumChildrenSingletonsRoundTrip[A]: String = macro ClassesFixtures.testEnumChildrenSingletonsRoundTripImpl[A]

  def testEnumMatchOnWithRemainders[A](expr: A, skipUnsupported: Boolean): String =
    macro ClassesFixtures.testEnumMatchOnWithRemaindersImpl[A]

  def testEnumMatchOnFailureInMio[A](expr: A): Data = macro ClassesFixtures.testEnumMatchOnFailureInMioImpl[A]

  def testEnumCasesGrouping[A]: Data = macro ClassesFixtures.testEnumCasesGroupingImpl[A]

  def testEnumCasesWithImpossibleGroups[A]: String = macro ClassesFixtures.testEnumCasesWithImpossibleGroupsImpl[A]

  def testMatchCaseAnyOf(value: Int, stable: Int, compared: Int): String = macro ClassesFixtures.testMatchCaseAnyOfImpl

  def testEnumCases[A]: Data = macro ClassesFixtures.testEnumCasesImpl[A]

  def testEnumCaseOf[A, B]: Data = macro ClassesFixtures.testEnumCaseOfImpl[A, B]

  def testEnumMatchOnWithInstances[A](expr: A): String = macro ClassesFixtures.testEnumMatchOnWithInstancesImpl[A]

  def testEnumMatchOnWithCasesFor[A, First, Second](expr: A): String =
    macro ClassesFixtures.testEnumMatchOnWithCasesForImpl[A, First, Second]

  def testEnumMatchOnWithGroups[A, Common](expr: A): String =
    macro ClassesFixtures.testEnumMatchOnWithGroupsImpl[A, Common]

  def testEnumParMatchCases[A](expr: A): Any = macro ClassesFixtures.testEnumParMatchCasesImpl[A]

  def testEnumMatchOnWithUnionInstance[A, Common](expr: A): String =
    macro ClassesFixtures.testEnumMatchOnWithUnionInstanceImpl[A, Common]

  def testEnumMatchOnWithAlternatingGroups[A](expr: A): String =
    macro ClassesFixtures.testEnumMatchOnWithAlternatingGroupsImpl[A]

  def testEnumMatchedValueNames[A](expr: A): String = macro ClassesFixtures.testEnumMatchedValueNamesImpl[A]

  def testEnumMatchOnAsChild[A](expr: A): String = macro ClassesFixtures.testEnumMatchOnAsChildImpl[A]

  def testJavaBeanSummary[A]: Data = macro ClassesFixtures.testJavaBeanSummaryImpl[A]

  def testJavaBeanConstructWithoutSettersRoundTrip[A]: String =
    macro ClassesFixtures.testJavaBeanConstructWithoutSettersRoundTripImpl[A]

  def testJavaBeanConstructVisibility[A]: Data = macro ClassesFixtures.testJavaBeanConstructVisibilityImpl[A]

  def testJavaBeanSetterErrorAggregation[A]: Data = macro ClassesFixtures.testJavaBeanSetterErrorAggregationImpl[A]

  def testEnumMatchOnFieldsRuntime[A](expr: A): String = macro ClassesFixtures.testEnumMatchOnFieldsRuntimeImpl[A]

  def testEnumMatchOnLeavesRuntime[A](expr: A): String = macro ClassesFixtures.testEnumMatchOnLeavesRuntimeImpl[A]

  def testFieldsOfNestedCons[A](list: Any): String = macro ClassesFixtures.testFieldsOfNestedConsImpl[A]

  def testSubtypesAreTheSameEachTime[A]: Boolean = macro ClassesFixtures.testSubtypesAreTheSameEachTimeImpl[A]
}
