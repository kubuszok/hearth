package hearth
package typed

import hearth.data.Data

import scala.quoted.*

// Hand-written, because they test what derivation entry points do: `Type.Ctor*.of` is rewritten by the cross-quotes
// plugin inside the macro bundle, from the macro's own type parameter.
final private class TypesFixturesOwnTypeParameters(q: Quotes)
    extends MacroCommonsScala3(using q),
      TypesFixturesImpl,
      TypesFixturesBundle {

  def ctor1OfOwnTypeParameter[F[_]: scala.quoted.Type]: Expr[String] = testCtor1OfOwnTypeParameter[F](Type.Ctor1.of[F])
  def ctor2OfOwnTypeParameter[F[_, _]: scala.quoted.Type]: Expr[String] =
    testCtor2OfOwnTypeParameter[F](Type.Ctor2.of[F])
  def ctor1ArgumentOrder[F[_]: scala.quoted.Type, A: scala.quoted.Type]: Expr[Data] =
    testCtor1ArgumentOrder[F, A](Type.Ctor1.of[F])
  def ctor2ArgumentOrder[F[_, _]: scala.quoted.Type, A: scala.quoted.Type]: Expr[Data] =
    testCtor2ArgumentOrder[F, A](Type.Ctor2.of[F])
  def quoteApplyingCtor1OfOwnTypeParameter[F[_]: scala.quoted.Type]: Expr[String] =
    testQuoteApplyingCtor1OfOwnTypeParameter[F](Type.Ctor1.of[F])
  def ctor3ArgumentOrder[F[_, _, _]: scala.quoted.Type, A: scala.quoted.Type]: Expr[Data] =
    testCtor3ArgumentOrder[F, A](Type.Ctor3.of[F])
  @scala.annotation.nowarn("msg=unused local definition") // left behind by the plugin's `CtorK1.of` expansion
  def ctorK1OfOwnTypeParameter[Alg[_[_]]: scala.quoted.Type]: Expr[String] =
    testCtorK1OfOwnTypeParameter[Alg](Type.CtorK1.of[Alg])
  @scala.annotation.nowarn("msg=unused local definition")
  def quoteApplyingCtorK1OfOwnTypeParameter[Alg[_[_]]: scala.quoted.Type]: Expr[String] =
    testQuoteApplyingCtorK1OfOwnTypeParameter[Alg](Type.CtorK1.of[Alg])
  @scala.annotation.nowarn("msg=unused local definition")
  def quoteWithCtorK1OfOwnTypeParameter[Alg[_[_]]: scala.quoted.Type]: Expr[String] =
    testQuoteWithCtorK1OfOwnTypeParameter[Alg](Type.CtorK1.of[Alg])
}

private object TypesFixturesOwnTypeParameters {

  def testCtor1OfOwnTypeParameterImpl[F[_]: Type](using q: Quotes): Expr[String] =
    new TypesFixturesOwnTypeParameters(q).ctor1OfOwnTypeParameter[F]

  def testCtor2OfOwnTypeParameterImpl[F[_, _]: Type](using q: Quotes): Expr[String] =
    new TypesFixturesOwnTypeParameters(q).ctor2OfOwnTypeParameter[F]

  def testCtor1ArgumentOrderImpl[F[_]: Type, A: Type](using q: Quotes): Expr[Data] =
    new TypesFixturesOwnTypeParameters(q).ctor1ArgumentOrder[F, A]

  def testCtor2ArgumentOrderImpl[F[_, _]: Type, A: Type](using q: Quotes): Expr[Data] =
    new TypesFixturesOwnTypeParameters(q).ctor2ArgumentOrder[F, A]

  def testCtor3ArgumentOrderImpl[F[_, _, _]: Type, A: Type](using q: Quotes): Expr[Data] =
    new TypesFixturesOwnTypeParameters(q).ctor3ArgumentOrder[F, A]

  def testQuoteApplyingCtor1OfOwnTypeParameterImpl[F[_]: Type](using q: Quotes): Expr[String] =
    new TypesFixturesOwnTypeParameters(q).quoteApplyingCtor1OfOwnTypeParameter[F]

  def testCtorK1OfOwnTypeParameterImpl[Alg[_[_]]: Type](using q: Quotes): Expr[String] =
    new TypesFixturesOwnTypeParameters(q).ctorK1OfOwnTypeParameter[Alg]

  def testQuoteApplyingCtorK1OfOwnTypeParameterImpl[Alg[_[_]]: Type](using q: Quotes): Expr[String] =
    new TypesFixturesOwnTypeParameters(q).quoteApplyingCtorK1OfOwnTypeParameter[Alg]

  def testQuoteWithCtorK1OfOwnTypeParameterImpl[Alg[_[_]]: Type](using q: Quotes): Expr[String] =
    new TypesFixturesOwnTypeParameters(q).quoteWithCtorK1OfOwnTypeParameter[Alg]
}

@CrossMacroBundle
private[typed] trait TypesFixturesScala3Impl { this: MacroCommonsScala3 =>

  /** `Type.CtorN.fromUntyped` has to match an ordinary alias of a type application (also of an opaque type) just like
    * the dealiased type - without unwrapping the opaque type itself.
    */
  def testCtorFromUntypedOnAliases[A: Type]: Expr[Data] = {
    given quotes: scala.quoted.Quotes = CrossQuotes.ctx
    import quotes.reflect.TypeRepr
    import hearth.examples.opaqueunderlying.{Refined, Wrapper}
    val refined = Type.Ctor2.fromUntyped[Refined](TypeRepr.of[Refined].asInstanceOf[UntypedType])
    val wrapper = Type.Ctor1.fromUntyped[Wrapper](TypeRepr.of[Wrapper].asInstanceOf[UntypedType])
    val list = Type.Ctor1.fromUntyped[List](TypeRepr.of[List].asInstanceOf[UntypedType])
    Expr(
      Data.map(
        "Refined" -> Data(refined.unapply(Type[A]).fold("<no match>") { case (a, c) =>
          s"${a.plainPrint}, ${c.plainPrint}"
        }),
        "Wrapper" -> Data(wrapper.unapply(Type[A]).fold("<no match>")(_.plainPrint)),
        "List" -> Data(list.unapply(Type[A]).fold("<no match>")(_.plainPrint))
      )
    )
  }

  @scala.annotation.nowarn
  def testTupleXXLCodec: Expr[Data] = {
    def oneWay[A: TypeCodec](value: A): Data = {
      val encoded = Type(value)
      Data.map(
        "encoded" -> Data(encoded.plainPrint)
      )
    }
    // Use scala.quoted.Type.of directly to avoid the cross-quotes plugin expansion
    // which would try to summon implicit Type["a"]/Type["b"] and loop.
    given quotes: scala.quoted.Quotes = CrossQuotes.ctx
    implicit val a: Type["a"] = scala.quoted.Type.of["a"].asInstanceOf[Type["a"]]
    implicit val b: Type["b"] = scala.quoted.Type.of["b"].asInstanceOf[Type["b"]]
    Expr(
      Data.map(
        "23-element tuple" -> oneWay[
          (
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a"
          )
        ](
          (
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a"
          )
        )
      )
    )
  }
}

trait TypesFixturesVersionSpecific {

  inline def testCtor1OfOwnTypeParameter[F[_]]: String = ${
    TypesFixturesOwnTypeParameters.testCtor1OfOwnTypeParameterImpl[F]
  }
  inline def testCtor2OfOwnTypeParameter[F[_, _]]: String = ${
    TypesFixturesOwnTypeParameters.testCtor2OfOwnTypeParameterImpl[F]
  }
  inline def testCtor1ArgumentOrder[F[_], A]: Data = ${
    TypesFixturesOwnTypeParameters.testCtor1ArgumentOrderImpl[F, A]
  }
  inline def testCtor2ArgumentOrder[F[_, _], A]: Data = ${
    TypesFixturesOwnTypeParameters.testCtor2ArgumentOrderImpl[F, A]
  }
  inline def testCtor3ArgumentOrder[F[_, _, _], A]: Data = ${
    TypesFixturesOwnTypeParameters.testCtor3ArgumentOrderImpl[F, A]
  }
  inline def testQuoteApplyingCtor1OfOwnTypeParameter[F[_]]: String = ${
    TypesFixturesOwnTypeParameters.testQuoteApplyingCtor1OfOwnTypeParameterImpl[F]
  }
  inline def testCtorK1OfOwnTypeParameter[Alg[_[_]]]: String = ${
    TypesFixturesOwnTypeParameters.testCtorK1OfOwnTypeParameterImpl[Alg]
  }
  inline def testQuoteApplyingCtorK1OfOwnTypeParameter[Alg[_[_]]]: String = ${
    TypesFixturesOwnTypeParameters.testQuoteApplyingCtorK1OfOwnTypeParameterImpl[Alg]
  }
  inline def testQuoteWithCtorK1OfOwnTypeParameter[Alg[_[_]]]: String = ${
    TypesFixturesOwnTypeParameters.testQuoteWithCtorK1OfOwnTypeParameterImpl[Alg]
  }

  @CrossMacro
  def testCtorFromUntypedOnAliases[A]: Data =
    CrossMacroBundle[TypesFixturesScala3Impl](_.testCtorFromUntypedOnAliases[A])

  @CrossMacro
  def testTupleXXLCodec: Data = CrossMacroBundle[TypesFixturesScala3Impl](_.testTupleXXLCodec)
}
