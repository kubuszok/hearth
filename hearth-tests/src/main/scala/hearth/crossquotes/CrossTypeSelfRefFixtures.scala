package hearth
package crossquotes

import hearth.data.Data

object CrossTypeSelfRefFixtures {

  @CrossMacro
  def testSelfReferentialImplicitType: Data =
    CrossMacroBundle[CrossTypeSelfRefFixturesImpl](_.testSelfReferentialImplicitType)

  @CrossMacro
  def testSelfReferentialImplicitCtor: Data =
    CrossMacroBundle[CrossTypeSelfRefFixturesImpl](_.testSelfReferentialImplicitCtor)

  @CrossMacro
  def testSelfReferentialImplicitTypeInObject: Data =
    CrossMacroBundle[CrossTypeSelfRefFixturesImpl](_.testSelfReferentialImplicitTypeInObject)
}
