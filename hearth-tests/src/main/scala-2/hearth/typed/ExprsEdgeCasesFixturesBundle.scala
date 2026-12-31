package hearth
package typed

@CrossMacroBundle
private[typed] trait ExprsEdgeCasesFixturesBundle extends ExprsEdgeCasesFixturesImpl { this: MacroCommonsScala2 =>

  import c.universe.Quasiquote

  // Untyped, so the implicit search is done where the expansion is typed.
  override protected def summonedWhereExpanded[A: Type]: Expr[A] =
    c.Expr[A](q"_root_.scala.Predef.implicitly[${Type[A]}]")

  override protected def summonedByMacroWhereExpanded[A: Type]: Expr[A] =
    c.Expr[A](q"_root_.hearth.examples.implicitdefinitions.SummonedByMacro[${Type[A]}]")
}
