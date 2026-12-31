package hearth
package typed

import hearth.data.Data

object SourceTextFixtures {

  @CrossMacro
  def testExprSourceText[A](expr: A): Data = CrossMacroBundle[SourceTextFixturesBundle](_.testExprSourceText[A](expr))

  @CrossMacro
  def testSyntheticSourceText: Data = CrossMacroBundle[SourceTextFixturesBundle](_.testSyntheticSourceText)

  @CrossMacro
  def testDestructuredSourceText[A](expr: A): Data =
    CrossMacroBundle[SourceTextFixturesBundle](_.testDestructuredSourceText[A](expr))
}
