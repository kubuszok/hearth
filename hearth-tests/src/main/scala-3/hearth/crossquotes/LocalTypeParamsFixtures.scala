package hearth
package crossquotes

import scala.quoted.*

final private class LocalTypeParamsFixtures(q: Quotes)
    extends MacroCommonsScala3(using q),
      CrossCtorInjectionFixturesImpl {

  def enumWithLocalParams[F[_]: scala.quoted.Type]: Expr[hearth.fp.Functor[F]] =
    testEnumWithLocalParams[F](using Type.Ctor1.of[F])
}

object LocalTypeParamsFixtures {

  inline def testEnumWithLocalParams[F[_]]: hearth.fp.Functor[F] = ${ testEnumWithLocalParamsImpl[F] }
  private def testEnumWithLocalParamsImpl[F[_]: Type](using q: Quotes): Expr[hearth.fp.Functor[F]] =
    new LocalTypeParamsFixtures(q).enumWithLocalParams[F]
}
