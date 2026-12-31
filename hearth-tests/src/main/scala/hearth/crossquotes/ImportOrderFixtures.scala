package hearth
package crossquotes

object ImportOrderFixtures {

  @CrossMacro
  def importBeforeTypeOf(expr: Any): String = CrossMacroBundle[ImportOrderFixturesImpl](_.importBeforeTypeOf(expr))

  @CrossMacro
  def importAfterTypeOf(expr: Any): String = CrossMacroBundle[ImportOrderFixturesImpl](_.importAfterTypeOf(expr))

  @CrossMacro
  def classBodyTypeOfBeforeImport: String = CrossMacroBundle[ImportOrderFixturesImpl](_.classBodyTypeOfBeforeImport)

  @CrossMacro
  def classBodyTypeOfAfterImport: String = CrossMacroBundle[ImportOrderFixturesImpl](_.classBodyTypeOfAfterImport)
}
