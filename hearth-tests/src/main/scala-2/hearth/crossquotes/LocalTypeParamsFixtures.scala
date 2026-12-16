package hearth
package crossquotes

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class LocalTypeParamsFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with CrossCtorInjectionFixturesImpl {

  def testEnumWithLocalParamsImpl[F[_]](implicit F: c.WeakTypeTag[F[Any]]): c.Expr[hearth.fp.Functor[F]] =
    testEnumWithLocalParams[F](Type.Ctor1.of[F])
}

object LocalTypeParamsFixtures {

  def testEnumWithLocalParams[F[_]]: hearth.fp.Functor[F] = macro LocalTypeParamsFixtures.testEnumWithLocalParamsImpl[F]
}
