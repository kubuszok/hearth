package hearth
package crossquotes

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class UserCtorFixtures(val c: blackbox.Context) extends MacroCommonsScala2 with UserCtorFixturesImpl {

  def testUserCtorsOfEveryKindImpl: c.Expr[Data] = testUserCtorsOfEveryKind

  def testUserCtorsOfAliasesAndVarianceImpl: c.Expr[Data] = testUserCtorsOfAliasesAndVariance

  def testUserCtorsComposedImpl: c.Expr[Data] = testUserCtorsComposed

  def testUserCtorsMisusedImpl: c.Expr[Data] = testUserCtorsMisused

  def testUserCtorsOnDecomposedConstructorsImpl: c.Expr[Data] = testUserCtorsOnDecomposedConstructors

  def testUserCtorOnTypeImpl[A: c.WeakTypeTag, Sub: c.WeakTypeTag]: c.Expr[Data] = testUserCtorOnType[A, Sub]

  def testUserCtorsBoundsImpl: c.Expr[Data] = testUserCtorsBounds
}

object UserCtorFixtures {

  def testUserCtorsOfEveryKind: Data = macro UserCtorFixtures.testUserCtorsOfEveryKindImpl

  def testUserCtorsOfAliasesAndVariance: Data = macro UserCtorFixtures.testUserCtorsOfAliasesAndVarianceImpl

  def testUserCtorsComposed: Data = macro UserCtorFixtures.testUserCtorsComposedImpl

  def testUserCtorsMisused: Data = macro UserCtorFixtures.testUserCtorsMisusedImpl

  def testUserCtorsOnDecomposedConstructors: Data = macro UserCtorFixtures.testUserCtorsOnDecomposedConstructorsImpl

  def testUserCtorOnType[A, Sub]: Data = macro UserCtorFixtures.testUserCtorOnTypeImpl[A, Sub]

  def testUserCtorsBounds: Data = macro UserCtorFixtures.testUserCtorsBoundsImpl
}
