package hearth

import hearth.data.Data

object EnclosuresFixtures {

  @CrossMacro
  def testEnclosingScope: Data = CrossMacroBundle[EnclosuresFixturesImpl](_.testEnclosingScope)

  @CrossMacro
  def testEnclosingScopeReachesPackage: Data =
    CrossMacroBundle[EnclosuresFixturesImpl](_.testEnclosingScopeReachesPackage)

  @CrossMacro
  def testCallEnclosingHelper: Int = CrossMacroBundle[EnclosuresFixturesImpl](_.testCallEnclosingHelper)

  @CrossMacro
  def testEnclosingLocalValues: Data = CrossMacroBundle[EnclosuresFixturesImpl](_.testEnclosingLocalValues)

  @CrossMacro
  def testSumEnclosingLocalInts: Int = CrossMacroBundle[EnclosuresFixturesImpl](_.testSumEnclosingLocalInts)

  @CrossMacro
  def testEnclosingClassHasSelfTypeMember: Data =
    CrossMacroBundle[EnclosuresFixturesImpl](_.testEnclosingClassHasSelfTypeMember)

  @CrossMacro
  def testEnclosingClassDeclaredMembers: Data =
    CrossMacroBundle[EnclosuresFixturesImpl](_.testEnclosingClassDeclaredMembers)

  @CrossMacro
  def testEnclosingMethodParameters: Data = CrossMacroBundle[EnclosuresFixturesImpl](_.testEnclosingMethodParameters)

  @CrossMacro
  def testSumEnclosingMethodParameters: Int =
    CrossMacroBundle[EnclosuresFixturesImpl](_.testSumEnclosingMethodParameters)

  @CrossMacro
  def testEnclosingMethodParameterNames: Data =
    CrossMacroBundle[EnclosuresFixturesImpl](_.testEnclosingMethodParameterNames)

  @CrossMacro
  def testEnclosureDetails: Data = CrossMacroBundle[EnclosuresFixturesImpl](_.testEnclosureDetails)

  @CrossMacro
  def testEnclosingValueType: String = CrossMacroBundle[EnclosuresFixturesImpl](_.testEnclosingValueType)

  @CrossMacro
  def testEnclosurePositionsSorted: Data = CrossMacroBundle[EnclosuresFixturesImpl](_.testEnclosurePositionsSorted)

  @CrossMacro
  def testUninferredMembers: Data = CrossMacroBundle[EnclosuresFixturesImpl](_.testUninferredMembers)

  @CrossMacro
  def testWire[A]: A = CrossMacroBundle[EnclosuresFixturesImpl](_.testWire[A])

  @CrossMacro
  def testDeclaredMemberNames: Data = CrossMacroBundle[EnclosuresFixturesImpl](_.testDeclaredMemberNames)

  @CrossMacro
  def testEnclosingScopeAsError: Data = CrossMacroBundle[EnclosuresFixturesImpl](_.testEnclosingScopeAsError)
}
