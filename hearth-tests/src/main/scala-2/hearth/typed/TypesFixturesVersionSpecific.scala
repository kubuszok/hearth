package hearth
package typed

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

// Hand-written, because they test what derivation entry points do: build `Type.Ctor*.of[F]` from the macro's own type
// parameter, which comes with a `WeakTypeTag` of it APPLIED.
final private class TypesFixturesOwnTypeParameters(val c: blackbox.Context)
    extends MacroCommonsScala2
    with TypesFixturesImpl
    with TypesFixturesBundle {

  def testCtor1OfOwnTypeParameterImpl[F[_]](implicit F: c.WeakTypeTag[F[Any]]): c.Expr[String] =
    testCtor1OfOwnTypeParameter[F](Type.Ctor1.of[F])
  def testCtor2OfOwnTypeParameterImpl[F[_, _]](implicit F: Type[F[Any, Any]]): c.Expr[String] =
    testCtor2OfOwnTypeParameter[F](Type.Ctor2.of[F])
  def testCtor1ArgumentOrderImpl[F[_], A: c.WeakTypeTag](implicit F: c.WeakTypeTag[F[Any]]): c.Expr[Data] =
    testCtor1ArgumentOrder[F, A](Type.Ctor1.of[F])
  def testCtor2ArgumentOrderImpl[F[_, _], A: c.WeakTypeTag](implicit F: c.WeakTypeTag[F[Any, Any]]): c.Expr[Data] =
    testCtor2ArgumentOrder[F, A](Type.Ctor2.of[F])
  def testCtor3ArgumentOrderImpl[F[_, _, _], A: c.WeakTypeTag](implicit
      F: c.WeakTypeTag[F[Any, Any, Any]]
  ): c.Expr[Data] =
    testCtor3ArgumentOrder[F, A](Type.Ctor3.of[F])
  def testQuoteApplyingCtor1OfOwnTypeParameterImpl[F[_]](implicit F: c.WeakTypeTag[F[Any]]): c.Expr[String] =
    testQuoteApplyingCtor1OfOwnTypeParameter[F](Type.Ctor1.of[F])
  def testCtorK1OfOwnTypeParameterImpl[Alg[_[_]]](implicit Alg: c.WeakTypeTag[Alg[Option]]): c.Expr[String] =
    testCtorK1OfOwnTypeParameter[Alg](Type.CtorK1.of[Alg])
  def testQuoteApplyingCtorK1OfOwnTypeParameterImpl[Alg[_[_]]](implicit
      Alg: c.WeakTypeTag[Alg[Option]]
  ): c.Expr[String] =
    testQuoteApplyingCtorK1OfOwnTypeParameter[Alg](Type.CtorK1.of[Alg])
  def testQuoteWithCtorK1OfOwnTypeParameterImpl[Alg[_[_]]](implicit
      Alg: c.WeakTypeTag[Alg[Option]]
  ): c.Expr[String] =
    testQuoteWithCtorK1OfOwnTypeParameter[Alg](Type.CtorK1.of[Alg])
}

trait TypesFixturesVersionSpecific {

  def testCtor1OfOwnTypeParameter[F[_]]: String =
    macro TypesFixturesOwnTypeParameters.testCtor1OfOwnTypeParameterImpl[F]
  def testCtor2OfOwnTypeParameter[F[_, _]]: String =
    macro TypesFixturesOwnTypeParameters.testCtor2OfOwnTypeParameterImpl[F]
  def testCtor1ArgumentOrder[F[_], A]: Data = macro TypesFixturesOwnTypeParameters.testCtor1ArgumentOrderImpl[F, A]
  def testCtor2ArgumentOrder[F[_, _], A]: Data = macro TypesFixturesOwnTypeParameters.testCtor2ArgumentOrderImpl[F, A]
  def testCtor3ArgumentOrder[F[_, _, _], A]: Data =
    macro TypesFixturesOwnTypeParameters.testCtor3ArgumentOrderImpl[F, A]
  def testQuoteApplyingCtor1OfOwnTypeParameter[F[_]]: String =
    macro TypesFixturesOwnTypeParameters.testQuoteApplyingCtor1OfOwnTypeParameterImpl[F]
  def testCtorK1OfOwnTypeParameter[Alg[_[_]]]: String =
    macro TypesFixturesOwnTypeParameters.testCtorK1OfOwnTypeParameterImpl[Alg]
  def testQuoteApplyingCtorK1OfOwnTypeParameter[Alg[_[_]]]: String =
    macro TypesFixturesOwnTypeParameters.testQuoteApplyingCtorK1OfOwnTypeParameterImpl[Alg]
  def testQuoteWithCtorK1OfOwnTypeParameter[Alg[_[_]]]: String =
    macro TypesFixturesOwnTypeParameters.testQuoteWithCtorK1OfOwnTypeParameterImpl[Alg]
}
