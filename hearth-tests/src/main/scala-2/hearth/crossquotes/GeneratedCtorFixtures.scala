package hearth
package crossquotes

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class GeneratedCtorFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with GeneratedCtorFixturesImpl {

  def testUserCtorsOfEveryKindImpl: c.Expr[Data] = testUserCtorsOfEveryKind

  def testUserCtorsOfAliasesAndVarianceImpl: c.Expr[Data] = testUserCtorsOfAliasesAndVariance

  def testUserCtorsComposedImpl: c.Expr[Data] = testUserCtorsComposed

  def testUserCtorsMisusedImpl: c.Expr[Data] = testUserCtorsMisused

  def testUserCtorsOnDecomposedConstructorsImpl: c.Expr[Data] = testUserCtorsOnDecomposedConstructors

  def testUserCtorOnTypeImpl[A: c.WeakTypeTag, Sub: c.WeakTypeTag]: c.Expr[Data] = testUserCtorOnType[A, Sub]

  def testUserCtorsBoundsImpl: c.Expr[Data] = testUserCtorsBounds
}

object GeneratedCtorFixtures {

  def testUserCtorsOfEveryKind: Data = macro GeneratedCtorFixtures.testUserCtorsOfEveryKindImpl

  def testUserCtorsOfAliasesAndVariance: Data = macro GeneratedCtorFixtures.testUserCtorsOfAliasesAndVarianceImpl

  def testUserCtorsComposed: Data = macro GeneratedCtorFixtures.testUserCtorsComposedImpl

  def testUserCtorsMisused: Data = macro GeneratedCtorFixtures.testUserCtorsMisusedImpl

  def testUserCtorsOnDecomposedConstructors: Data =
    macro GeneratedCtorFixtures.testUserCtorsOnDecomposedConstructorsImpl

  def testUserCtorOnType[A, Sub]: Data = macro GeneratedCtorFixtures.testUserCtorOnTypeImpl[A, Sub]

  def testUserCtorsBounds: Data = macro GeneratedCtorFixtures.testUserCtorsBoundsImpl
}
