package hearth
package crossquotes

import hearth.data.Data

import scala.quoted.*

final private class UserCtorFixtures(q: Quotes) extends MacroCommonsScala3(using q), UserCtorFixturesImpl

object UserCtorFixtures {

  inline def testUserCtorsOfEveryKind: Data = ${ testUserCtorsOfEveryKindImpl }
  private def testUserCtorsOfEveryKindImpl(using q: Quotes): Expr[Data] =
    new UserCtorFixtures(q).testUserCtorsOfEveryKind

  inline def testUserCtorsOfAliasesAndVariance: Data = ${ testUserCtorsOfAliasesAndVarianceImpl }
  private def testUserCtorsOfAliasesAndVarianceImpl(using q: Quotes): Expr[Data] =
    new UserCtorFixtures(q).testUserCtorsOfAliasesAndVariance

  inline def testUserCtorsComposed: Data = ${ testUserCtorsComposedImpl }
  private def testUserCtorsComposedImpl(using q: Quotes): Expr[Data] =
    new UserCtorFixtures(q).testUserCtorsComposed

  inline def testUserCtorsMisused: Data = ${ testUserCtorsMisusedImpl }
  private def testUserCtorsMisusedImpl(using q: Quotes): Expr[Data] =
    new UserCtorFixtures(q).testUserCtorsMisused

  inline def testUserCtorsOnDecomposedConstructors: Data = ${ testUserCtorsOnDecomposedConstructorsImpl }
  private def testUserCtorsOnDecomposedConstructorsImpl(using q: Quotes): Expr[Data] =
    new UserCtorFixtures(q).testUserCtorsOnDecomposedConstructors

  inline def testUserCtorOnType[A, Sub]: Data = ${ testUserCtorOnTypeImpl[A, Sub] }
  private def testUserCtorOnTypeImpl[A: Type, Sub: Type](using q: Quotes): Expr[Data] =
    new UserCtorFixtures(q).testUserCtorOnType[A, Sub]

  inline def testUserCtorsBounds: Data = ${ testUserCtorsBoundsImpl }
  private def testUserCtorsBoundsImpl(using q: Quotes): Expr[Data] =
    new UserCtorFixtures(q).testUserCtorsBounds
}
