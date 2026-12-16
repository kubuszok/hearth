package hearth
package crossquotes

import scala.quoted.*

final private class LocalTypeParamsFixtures(q: Quotes)
    extends MacroCommonsScala3(using q),
      CrossCtorInjectionFixturesImpl {

  def enumWithLocalParams[F[_]: scala.quoted.Type]: Expr[hearth.fp.Functor[F]] =
    testEnumWithLocalParams[F](using Type.Ctor1.of[F])

  def traverseWithLocalParams[F[_]: scala.quoted.Type]: Expr[hearth.fp.Traverse[F]] =
    testTraverseWithLocalParams[F](using Type.Ctor1.of[F])
}

object LocalTypeParamsFixtures {

  inline def testEnumWithLocalParams[F[_]]: hearth.fp.Functor[F] = ${ testEnumWithLocalParamsImpl[F] }
  private def testEnumWithLocalParamsImpl[F[_]: Type](using q: Quotes): Expr[hearth.fp.Functor[F]] =
    new LocalTypeParamsFixtures(q).enumWithLocalParams[F]

  inline def testTraverseWithLocalParams[F[_]]: hearth.fp.Traverse[F] = ${ testTraverseWithLocalParamsImpl[F] }
  private def testTraverseWithLocalParamsImpl[F[_]: Type](using q: Quotes): Expr[hearth.fp.Traverse[F]] =
    new LocalTypeParamsFixtures(q).traverseWithLocalParams[F]

  inline def testHigherKindedLocalParam: data.Data = ${ testHigherKindedLocalParamImpl }
  private def testHigherKindedLocalParamImpl(using q: Quotes): Expr[data.Data] =
    new LocalTypeParamsFixtures(q).testHigherKindedLocalParam

  inline def testLocalParamAsArgument: data.Data = ${ testLocalParamAsArgumentImpl }
  private def testLocalParamAsArgumentImpl(using q: Quotes): Expr[data.Data] =
    new LocalTypeParamsFixtures(q).testLocalParamAsArgument
}
