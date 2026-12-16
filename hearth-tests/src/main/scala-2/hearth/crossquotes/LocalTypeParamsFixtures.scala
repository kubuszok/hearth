package hearth
package crossquotes

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class LocalTypeParamsFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with CrossCtorInjectionFixturesImpl {

  def testEnumWithLocalParamsImpl[F[_]](implicit F: c.WeakTypeTag[F[Any]]): c.Expr[hearth.fp.Functor[F]] =
    testEnumWithLocalParams[F](Type.Ctor1.of[F])

  def testTraverseWithLocalParamsImpl[F[_]](implicit F: c.WeakTypeTag[F[Any]]): c.Expr[hearth.fp.Traverse[F]] =
    testTraverseWithLocalParams[F](Type.Ctor1.of[F])

  def testHigherKindedLocalParamImpl: c.Expr[data.Data] = testHigherKindedLocalParam

  def testLocalParamAsArgumentImpl: c.Expr[data.Data] = testLocalParamAsArgument
}

object LocalTypeParamsFixtures {

  def testEnumWithLocalParams[F[_]]: hearth.fp.Functor[F] = macro LocalTypeParamsFixtures.testEnumWithLocalParamsImpl[F]

  def testTraverseWithLocalParams[F[_]]: hearth.fp.Traverse[F] =
    macro LocalTypeParamsFixtures.testTraverseWithLocalParamsImpl[F]

  def testHigherKindedLocalParam: data.Data = macro LocalTypeParamsFixtures.testHigherKindedLocalParamImpl

  def testLocalParamAsArgument: data.Data = macro LocalTypeParamsFixtures.testLocalParamAsArgumentImpl
}
