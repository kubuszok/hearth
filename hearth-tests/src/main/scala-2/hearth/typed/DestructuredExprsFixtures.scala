package hearth
package typed

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class DestructuredExprsFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with DestructuredExprsFixturesImpl {

  def testParseGeneralImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testParseGeneral[A](expr)

  def testParseFieldPathImpl[A: c.WeakTypeTag, B: c.WeakTypeTag](lambda: c.Expr[A => B]): c.Expr[Data] =
    testParseFieldPath[A, B](lambda)

  def testParseLambdaImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testParseLambda[A](expr)

  def testCollectMethodCallsImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testCollectMethodCalls[A](expr)

  def testOutermostMethodCallImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testOutermostMethodCall[A](expr)

  def testParseDetailedImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testParseDetailed[A](expr)

  def testMarkerPathImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testMarkerPath[A](expr)

  def testParseBindingsImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testParseBindings[A](expr)

  def testFindReferencesImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testFindReferences[A](expr)

  def testFindCallsImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] = testFindCalls[A](expr)

  def testSkipContextualWrappersImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testSkipContextualWrappers[A](expr)

  def testReceiverChainImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testReceiverChain[A](expr)

  def testPlainPrintsImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testPlainPrints[A](expr)

  def testStatementsImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testStatements[A](expr)

  def testNodeSummariesImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testNodeSummaries[A](expr)

  def testReferenceOrderImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testReferenceOrder[A](expr)

  def testReceiverImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testReceiver[A](expr)

  def testLambdaPartMovedOutOfLambdaImpl(mode: c.Expr[String], lambda: c.Expr[List[Int] => List[Int]]): c.Expr[Data] =
    testLambdaPartMovedOutOfLambda(mode, lambda)

  def testLocalBindingsImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testLocalBindings[A](expr)

  def testBindingRhsImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testBindingRhs[A](expr)

  def testAppliedMirrorsExpectationsImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testAppliedMirrorsExpectations[A](expr)
}

object DestructuredExprsFixtures {

  def testParseGeneral[A](expr: A): Data = macro DestructuredExprsFixtures.testParseGeneralImpl[A]

  def testParseFieldPath[A, B](lambda: A => B): Data = macro DestructuredExprsFixtures.testParseFieldPathImpl[A, B]

  def testParseLambda[A](expr: A): Data = macro DestructuredExprsFixtures.testParseLambdaImpl[A]

  def testCollectMethodCalls[A](expr: A): Data = macro DestructuredExprsFixtures.testCollectMethodCallsImpl[A]

  def testOutermostMethodCall[A](expr: A): Data = macro DestructuredExprsFixtures.testOutermostMethodCallImpl[A]

  def testParseDetailed[A](expr: A): Data = macro DestructuredExprsFixtures.testParseDetailedImpl[A]

  def testMarkerPath[A](expr: A): Data = macro DestructuredExprsFixtures.testMarkerPathImpl[A]

  def testParseBindings[A](expr: A): Data = macro DestructuredExprsFixtures.testParseBindingsImpl[A]

  def testFindReferences[A](expr: A): Data = macro DestructuredExprsFixtures.testFindReferencesImpl[A]

  def testFindCalls[A](expr: A): Data = macro DestructuredExprsFixtures.testFindCallsImpl[A]

  def testSkipContextualWrappers[A](expr: A): Data = macro DestructuredExprsFixtures.testSkipContextualWrappersImpl[A]

  def testReceiverChain[A](expr: A): Data = macro DestructuredExprsFixtures.testReceiverChainImpl[A]

  def testPlainPrints[A](expr: A): Data = macro DestructuredExprsFixtures.testPlainPrintsImpl[A]

  def testStatements[A](expr: A): Data = macro DestructuredExprsFixtures.testStatementsImpl[A]

  def testNodeSummaries[A](expr: A): Data = macro DestructuredExprsFixtures.testNodeSummariesImpl[A]

  def testReferenceOrder[A](expr: A): Data = macro DestructuredExprsFixtures.testReferenceOrderImpl[A]

  def testReceiver[A](expr: A): Data = macro DestructuredExprsFixtures.testReceiverImpl[A]

  def testLambdaPartMovedOutOfLambda(mode: String, lambda: List[Int] => List[Int]): Data =
    macro DestructuredExprsFixtures.testLambdaPartMovedOutOfLambdaImpl

  def testLocalBindings[A](expr: A): Data = macro DestructuredExprsFixtures.testLocalBindingsImpl[A]

  def testBindingRhs[A](expr: A): Data = macro DestructuredExprsFixtures.testBindingRhsImpl[A]

  def testAppliedMirrorsExpectations[A](expr: A): Data =
    macro DestructuredExprsFixtures.testAppliedMirrorsExpectationsImpl[A]
}
