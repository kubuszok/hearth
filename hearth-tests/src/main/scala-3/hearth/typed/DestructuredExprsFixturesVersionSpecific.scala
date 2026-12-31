package hearth
package typed

trait DestructuredExprsFixturesVersionSpecific {

  /** The argument is passed to a context-function-typed parameter, so the compiler wraps it in a contextual lambda. */
  @CrossMacro
  def testSkipContextualWrappersOfSelector(
      selector: hearth.examples.parsed_exprs.Ctx ?=> hearth.examples.parsed_exprs.Person => String
  ): hearth.data.Data = CrossMacroBundle[DestructuredExprsFixturesImpl](
    _.testSkipContextualWrappers[hearth.examples.parsed_exprs.Ctx ?=> hearth.examples.parsed_exprs.Person => String](
      selector
    )
  )
}
