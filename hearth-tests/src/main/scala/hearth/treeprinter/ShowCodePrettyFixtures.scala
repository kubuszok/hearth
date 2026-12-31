package hearth
package treeprinter

object ShowCodePrettyFixtures {

  @CrossMacro
  def testExprPrettyPrint[A](expr: A): String =
    CrossMacroBundle[ShowCodePrettyFixturesImpl](_.testExprPrettyPrint[A](expr))

  @CrossMacro
  def testExprPlainPrint[A](expr: A): String =
    CrossMacroBundle[ShowCodePrettyFixturesImpl](_.testExprPlainPrint[A](expr))

  @CrossMacro
  def testExprPrettyAST[A](expr: A): String = CrossMacroBundle[ShowCodePrettyFixturesImpl](_.testExprPrettyAST[A](expr))

  @CrossMacro
  def testExprPlainAST[A](expr: A): String = CrossMacroBundle[ShowCodePrettyFixturesImpl](_.testExprPlainAST[A](expr))

  @CrossMacro
  def testTypePrettyPrint[A]: String = CrossMacroBundle[ShowCodePrettyFixturesImpl](_.testTypePrettyPrint[A])

  @CrossMacro
  def testTypePlainPrint[A]: String = CrossMacroBundle[ShowCodePrettyFixturesImpl](_.testTypePlainPrint[A])
}
