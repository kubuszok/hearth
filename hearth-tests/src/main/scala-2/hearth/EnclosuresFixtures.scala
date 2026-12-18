package hearth

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class EnclosuresFixtures(val c: blackbox.Context) extends MacroCommonsScala2 with EnclosuresFixturesImpl {

  def testEnclosingScopeImpl: c.Expr[Data] = testEnclosingScope
  def testEnclosingScopeReachesPackageImpl: c.Expr[Data] = testEnclosingScopeReachesPackage
  def testCallEnclosingHelperImpl: c.Expr[Int] = testCallEnclosingHelper
  def testEnclosingLocalValuesImpl: c.Expr[Data] = testEnclosingLocalValues
  def testSumEnclosingLocalIntsImpl: c.Expr[Int] = testSumEnclosingLocalInts
  def testEnclosingClassHasSelfTypeMemberImpl: c.Expr[Data] = testEnclosingClassHasSelfTypeMember
  def testEnclosingClassDeclaredMembersImpl: c.Expr[Data] = testEnclosingClassDeclaredMembers
  def testEnclosingMethodParametersImpl: c.Expr[Data] = testEnclosingMethodParameters
  def testEnclosingMethodParameterNamesImpl: c.Expr[Data] = testEnclosingMethodParameterNames
  def testSumEnclosingMethodParametersImpl: c.Expr[Int] = testSumEnclosingMethodParameters
  def testEnclosureDetailsImpl: c.Expr[Data] = testEnclosureDetails
  def testEnclosingValueTypeImpl: c.Expr[String] = testEnclosingValueType
  def testEnclosurePositionsSortedImpl: c.Expr[Data] = testEnclosurePositionsSorted
  def testUninferredMembersImpl: c.Expr[Data] = testUninferredMembers
  def testWireImpl[A: c.WeakTypeTag]: c.Expr[A] = testWire[A]
  def testDeclaredMemberNamesImpl: c.Expr[Data] = testDeclaredMemberNames
  def testInnermostEnclosureAsErrorImpl: c.Expr[Data] = testInnermostEnclosureAsError
}

object EnclosuresFixtures {

  def testEnclosingScope: Data = macro EnclosuresFixtures.testEnclosingScopeImpl
  def testEnclosingScopeReachesPackage: Data = macro EnclosuresFixtures.testEnclosingScopeReachesPackageImpl
  def testCallEnclosingHelper: Int = macro EnclosuresFixtures.testCallEnclosingHelperImpl
  def testEnclosingLocalValues: Data = macro EnclosuresFixtures.testEnclosingLocalValuesImpl
  def testSumEnclosingLocalInts: Int = macro EnclosuresFixtures.testSumEnclosingLocalIntsImpl
  def testEnclosingClassHasSelfTypeMember: Data = macro EnclosuresFixtures.testEnclosingClassHasSelfTypeMemberImpl
  def testEnclosingClassDeclaredMembers: Data = macro EnclosuresFixtures.testEnclosingClassDeclaredMembersImpl
  def testEnclosingMethodParameters: Data = macro EnclosuresFixtures.testEnclosingMethodParametersImpl
  def testSumEnclosingMethodParameters: Int = macro EnclosuresFixtures.testSumEnclosingMethodParametersImpl
  def testEnclosingMethodParameterNames: Data = macro EnclosuresFixtures.testEnclosingMethodParameterNamesImpl
  def testEnclosureDetails: Data = macro EnclosuresFixtures.testEnclosureDetailsImpl
  def testEnclosingValueType: String = macro EnclosuresFixtures.testEnclosingValueTypeImpl
  def testEnclosurePositionsSorted: Data = macro EnclosuresFixtures.testEnclosurePositionsSortedImpl
  def testUninferredMembers: Data = macro EnclosuresFixtures.testUninferredMembersImpl
  def testWire[A]: A = macro EnclosuresFixtures.testWireImpl[A]
  def testDeclaredMemberNames: Data = macro EnclosuresFixtures.testDeclaredMemberNamesImpl
  def testInnermostEnclosureAsError: Data = macro EnclosuresFixtures.testInnermostEnclosureAsErrorImpl
}
