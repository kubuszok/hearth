package hearth
package typed

@CrossMacroBundle
private[typed] trait SourceTextFixturesBundle extends SourceTextFixturesImpl { this: MacroCommonsScala2 =>

  // NoPosition has no source, so sourceCode is None.
  override protected def noSourcePositionSourceCode: Option[String] = Position.sourceCode(c.universe.NoPosition)
}
