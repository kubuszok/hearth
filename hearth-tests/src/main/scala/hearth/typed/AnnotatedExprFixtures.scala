package hearth
package typed

object AnnotatedExprFixtures extends AnnotatedExprFixturesVersionSpecific {

  @CrossMacro
  def testNowarn[A](value: A): A = CrossMacroBundle[AnnotatedExprFixturesImpl](_.testNowarn[A](value))

  @CrossMacro
  def testNowarnMsg[A](value: A): A = CrossMacroBundle[AnnotatedExprFixturesImpl](_.testNowarnMsg[A](value))

  @CrossMacro
  def testSuppressWarnings[A](value: A): A =
    CrossMacroBundle[AnnotatedExprFixturesImpl](_.testSuppressWarnings[A](value))

  @CrossMacro
  def testNowarnMsgRendered[A](value: A): String =
    CrossMacroBundle[AnnotatedExprFixturesImpl](_.testNowarnMsgRendered[A](value))
}
