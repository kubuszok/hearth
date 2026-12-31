package hearth
package typed

import hearth.data.Data

object DestructuredExprsFixtures extends DestructuredExprsFixturesVersionSpecific {

  @CrossMacro
  def testParseGeneral[A](expr: A): Data = CrossMacroBundle[DestructuredExprsFixturesImpl](_.testParseGeneral[A](expr))

  @CrossMacro
  def testParseFieldPath[A, B](lambda: A => B): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testParseFieldPath[A, B](lambda))

  @CrossMacro
  def testParseLambda[A](expr: A): Data = CrossMacroBundle[DestructuredExprsFixturesImpl](_.testParseLambda[A](expr))

  @CrossMacro
  def testCollectMethodCalls[A](expr: A): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testCollectMethodCalls[A](expr))

  @CrossMacro
  def testOutermostMethodCall[A](expr: A): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testOutermostMethodCall[A](expr))

  @CrossMacro
  def testParseDetailed[A](expr: A): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testParseDetailed[A](expr))

  @CrossMacro
  def testMarkerPath[A](expr: A): Data = CrossMacroBundle[DestructuredExprsFixturesImpl](_.testMarkerPath[A](expr))

  @CrossMacro
  def testParseBindings[A](expr: A): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testParseBindings[A](expr))

  @CrossMacro
  def testFindReferences[A](expr: A): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testFindReferences[A](expr))

  @CrossMacro
  def testFindCalls[A](expr: A): Data = CrossMacroBundle[DestructuredExprsFixturesImpl](_.testFindCalls[A](expr))

  @CrossMacro
  def testSkipContextualWrappers[A](expr: A): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testSkipContextualWrappers[A](expr))

  @CrossMacro
  def testReceiverChain[A](expr: A): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testReceiverChain[A](expr))

  @CrossMacro
  def testPlainPrints[A](expr: A): Data = CrossMacroBundle[DestructuredExprsFixturesImpl](_.testPlainPrints[A](expr))

  @CrossMacro
  def testStatements[A](expr: A): Data = CrossMacroBundle[DestructuredExprsFixturesImpl](_.testStatements[A](expr))

  @CrossMacro
  def testNodeSummaries[A](expr: A): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testNodeSummaries[A](expr))

  @CrossMacro
  def testReferenceOrder[A](expr: A): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testReferenceOrder[A](expr))

  @CrossMacro
  def testReceiver[A](expr: A): Data = CrossMacroBundle[DestructuredExprsFixturesImpl](_.testReceiver[A](expr))

  @CrossMacro
  def testLambdaPartMovedOutOfLambda(mode: String, lambda: List[Int] => List[Int]): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testLambdaPartMovedOutOfLambda(mode, lambda))

  @CrossMacro
  def testLocalBindings[A](expr: A): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testLocalBindings[A](expr))

  @CrossMacro
  def testBindingRhs[A](expr: A): Data = CrossMacroBundle[DestructuredExprsFixturesImpl](_.testBindingRhs[A](expr))

  @CrossMacro
  def testAppliedMirrorsExpectations[A](expr: A): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testAppliedMirrorsExpectations[A](expr))

  // Called with polymorphic lambdas, so only by Scala 3 tests.
  @CrossMacro
  def testParsePolymorphic[A](expr: A): Data =
    CrossMacroBundle[DestructuredExprsFixturesImpl](_.testParsePolymorphic[A](expr))
}
