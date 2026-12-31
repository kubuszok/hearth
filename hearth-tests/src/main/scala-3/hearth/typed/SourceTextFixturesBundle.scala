package hearth
package typed

@CrossMacroBundle
private[typed] trait SourceTextFixturesBundle extends SourceTextFixturesImpl { this: MacroCommonsScala3 =>

  // On Scala 3 every term built during macro expansion inherits the macro-expansion position, so there is no
  // positionless term. We construct a Position with a deliberately out-of-range span (start > end) so that
  // Position.sourceCode's guard returns None.
  override protected def noSourcePositionSourceCode: Option[String] = {
    val sourceFile = quotes.reflect.Position.ofMacroExpansion.sourceFile
    val invalid = quotes.reflect.Position(sourceFile, sourceFile.content.fold(0)(_.length) + 10, 0)
    this.Position.sourceCode(invalid)
  }
}
