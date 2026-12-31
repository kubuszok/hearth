package hearth
package typed

@CrossMacroBundle
private[typed] trait AnnotatedExprFixturesScala2Impl extends AnnotatedExprFixturesImpl {
  this: MacroCommons & AnnotatedExprFixturesScala2Platform =>

  protected def typecheckedInMacro[A](expr: Expr[A]): Expr[A]

  def testNowarnTypecheckedInMacro[A: Type](value: Expr[A]): Expr[A] = typecheckedInMacro(testNowarn[A](value))
}

private[typed] trait AnnotatedExprFixturesScala2Platform extends AnnotatedExprFixturesScala2Impl {
  this: MacroCommonsScala2 =>

  // Typed before the macro returns, so before the expansion gets its positions.
  override protected def typecheckedInMacro[A](expr: Expr[A]): Expr[A] = c.Expr[A](c.typecheck(expr.tree))
}

trait AnnotatedExprFixturesVersionSpecific {

  @CrossMacro
  def testNowarnTypecheckedInMacro[A](value: A): A =
    CrossMacroBundle[AnnotatedExprFixturesScala2Impl](_.testNowarnTypecheckedInMacro[A](value))
}
