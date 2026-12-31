package hearth
package crossquotes

import hearth.data.Data

object BoundedCtorFixtures {

  @CrossMacro
  def testUpperBounded1[In]: Data = CrossMacroBundle[BoundedCtorFixturesImpl](_.testUpperBounded1[In])

  @CrossMacro
  def testUpperBounded2[In]: Data = CrossMacroBundle[BoundedCtorFixturesImpl](_.testUpperBounded2[In])

  @CrossMacro
  def testBounded1[In]: Data = CrossMacroBundle[BoundedCtorFixturesImpl](_.testBounded1[In])
}
