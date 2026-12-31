package hearth
package crossquotes

import hearth.data.Data

object BoundedCtorWildcardMatchFixtures {

  @CrossMacro
  def testCtor1UpperBoundedMatch[In]: Data =
    CrossMacroBundle[BoundedCtorWildcardMatchFixturesImpl](_.testCtor1UpperBoundedMatch[In])

  @CrossMacro
  def testCtor2UpperBoundedMatch[In]: Data =
    CrossMacroBundle[BoundedCtorWildcardMatchFixturesImpl](_.testCtor2UpperBoundedMatch[In])

  @CrossMacro
  def testCtor1BoundedMatch[In]: Data =
    CrossMacroBundle[BoundedCtorWildcardMatchFixturesImpl](_.testCtor1BoundedMatch[In])
}
