package hearth
package typed

@CrossMacroBundle
private[typed] trait ExprsEdgeCasesFixturesBundle extends ExprsEdgeCasesFixturesImpl { this: MacroCommonsScala3 =>

  // `summonInline` and macros in a quote are expanded where the expansion is inlined.
  override protected def summonedWhereExpanded[A: Type]: Expr[A] = {
    given scala.quoted.Quotes = quotes
    '{ scala.compiletime.summonInline[A] }
  }

  override protected def summonedByMacroWhereExpanded[A: Type]: Expr[A] = {
    given scala.quoted.Quotes = quotes
    '{ hearth.examples.implicitdefinitions.SummonedByMacro[A] }
  }
}
