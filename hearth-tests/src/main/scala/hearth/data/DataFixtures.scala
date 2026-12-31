package hearth
package data

object DataFixtures {

  @CrossMacro
  def example: Data = CrossMacroBundle[DataFixturesImpl](_.example)

  @CrossMacro
  def exampleEdgeCases: Data = CrossMacroBundle[DataFixturesImpl](_.exampleEdgeCases)

  @CrossMacro
  def exampleEmptyMap: Data = CrossMacroBundle[DataFixturesImpl](_.exampleEmptyMap)

  @CrossMacro
  def exampleNestedEmptyMap: Data = CrossMacroBundle[DataFixturesImpl](_.exampleNestedEmptyMap)
}
