package hearth
package crossquotes

import hearth.data.Data

object CrossExprsFixtures {

  @CrossMacro
  def testExprOf[ExampleType](example: ExampleType): Data =
    CrossMacroBundle[CrossExprsFixturesImpl](_.testExprOf[ExampleType](example))
}
