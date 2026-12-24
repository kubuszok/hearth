package hearth
package crossquotes

import hearth.data.Data
import hearth.examples.kinds.{Arity2, HigherKinded1}
import hearth.examples.userctors.*

/** Type constructors of kinds that Hearth does not ship, defined the way users define them. */
trait UserCtorFixturesImpl { this: MacroCommons =>

  // F[_[_], _]
  trait CtorK2[HKT[_[_], _]] extends Type.Ctor {
    final def apply[F[_], A](implicit F: Type.Ctor1[F], A: Type[A]): Type[HKT[F, A]] =
      Type.Ctor.applyArguments[HKT[F, A]](this)(F.asUntyped, UntypedType.fromTyped[A])
    final def unapply[X](X: Type[X]): Option[(Type.Ctor1[AnyK1], ??)] =
      Type.Ctor.unapplyArguments(this, X).map { args =>
        (Type.Ctor1.fromUntyped[AnyK1](args(0)), UntypedType.toTyped[Any](args(1)).as_??)
      }
  }
  object CtorK2 {
    def of[HKT[_[_], _]](implicit HKT: Type.Ctor.Of[CtorK2[HKT]]): CtorK2[HKT] = fromUntyped[HKT](HKT.asUntyped)
    def fromUntyped[HKT[_[_], _]](untyped: UntypedType): CtorK2[HKT] = new CtorK2[HKT] {
      val asUntyped: UntypedType = untyped
    }
  }

  // F[_, _[_]]
  trait CtorK2Rev[HKT[_, _[_]]] extends Type.Ctor {
    final def apply[A, F[_]](implicit A: Type[A], F: Type.Ctor1[F]): Type[HKT[A, F]] =
      Type.Ctor.applyArguments[HKT[A, F]](this)(UntypedType.fromTyped[A], F.asUntyped)
    final def unapply[X](X: Type[X]): Option[(??, Type.Ctor1[AnyK1])] =
      Type.Ctor.unapplyArguments(this, X).map { args =>
        (UntypedType.toTyped[Any](args(0)).as_??, Type.Ctor1.fromUntyped[AnyK1](args(1)))
      }
  }
  object CtorK2Rev {
    def of[HKT[_, _[_]]](implicit HKT: Type.Ctor.Of[CtorK2Rev[HKT]]): CtorK2Rev[HKT] = new CtorK2Rev[HKT] {
      val asUntyped: UntypedType = HKT.asUntyped
    }
  }

  // F[_[_], _[_]]
  trait CtorKK[HKT[_[_], _[_]]] extends Type.Ctor {
    final def apply[F[_], G[_]](implicit F: Type.Ctor1[F], G: Type.Ctor1[G]): Type[HKT[F, G]] =
      Type.Ctor.applyArguments[HKT[F, G]](this)(F.asUntyped, G.asUntyped)
    final def unapply[X](X: Type[X]): Option[(Type.Ctor1[AnyK1], Type.Ctor1[AnyK1])] =
      Type.Ctor.unapplyArguments(this, X).map { args =>
        (Type.Ctor1.fromUntyped[AnyK1](args(0)), Type.Ctor1.fromUntyped[AnyK1](args(1)))
      }
  }
  object CtorKK {
    def of[HKT[_[_], _[_]]](implicit HKT: Type.Ctor.Of[CtorKK[HKT]]): CtorKK[HKT] = new CtorKK[HKT] {
      val asUntyped: UntypedType = HKT.asUntyped
    }
  }

  // F[_[_, _]]
  trait CtorOverBinary[HKT[_[_, _]]] extends Type.Ctor {
    final def apply[G[_, _]](implicit G: Type.Ctor2[G]): Type[HKT[G]] =
      Type.Ctor.applyArguments[HKT[G]](this)(G.asUntyped)
    final def unapply[X](X: Type[X]): Option[Type.Ctor2[AnyK2]] =
      Type.Ctor.unapplyArguments(this, X).map(args => Type.Ctor2.fromUntyped[AnyK2](args(0)))
  }
  object CtorOverBinary {
    def of[HKT[_[_, _]]](implicit HKT: Type.Ctor.Of[CtorOverBinary[HKT]]): CtorOverBinary[HKT] =
      new CtorOverBinary[HKT] { val asUntyped: UntypedType = HKT.asUntyped }
  }

  // F[_[_[_]]]
  trait CtorOverK1[HKT[_[_[_]]]] extends Type.Ctor {
    final def apply[G[_[_]]](implicit G: Type.CtorK1[G]): Type[HKT[G]] =
      Type.Ctor.applyArguments[HKT[G]](this)(G.asUntyped)
    final def unapply[X](X: Type[X]): Option[UntypedType] =
      Type.Ctor.unapplyArguments(this, X).map(_.head)
  }
  object CtorOverK1 {
    def of[HKT[_[_[_]]]](implicit HKT: Type.Ctor.Of[CtorOverK1[HKT]]): CtorOverK1[HKT] =
      new CtorOverK1[HKT] { val asUntyped: UntypedType = HKT.asUntyped }
  }

  // F[_[+_], -_]
  trait CtorVariant[HKT[_[+_], -_]] extends Type.Ctor {
    final def unapply[X](X: Type[X]): Option[(UntypedType, ??)] =
      Type.Ctor.unapplyArguments(this, X).map(args => (args(0), UntypedType.toTyped[Any](args(1)).as_??))
  }
  object CtorVariant {
    def of[HKT[_[+_], -_]](implicit HKT: Type.Ctor.Of[CtorVariant[HKT]]): CtorVariant[HKT] =
      new CtorVariant[HKT] { val asUntyped: UntypedType = HKT.asUntyped }
  }

  // F[_ <: AnyVal, _[_]]
  trait CtorValK[HKT[_ <: AnyVal, _[_]]] extends Type.Ctor {
    final def apply[A <: AnyVal, F[_]](implicit A: Type[A], F: Type.Ctor1[F]): Type[HKT[A, F]] =
      Type.Ctor.applyArguments[HKT[A, F]](this)(UntypedType.fromTyped[A], F.asUntyped)
    final def unapply[X](X: Type[X]): Option[(??, Type.Ctor1[AnyK1])] =
      Type.Ctor.unapplyArguments(this, X).map { args =>
        (UntypedType.toTyped[Any](args(0)).as_??, Type.Ctor1.fromUntyped[AnyK1](args(1)))
      }
  }
  object CtorValK {
    def of[HKT[_ <: AnyVal, _[_]]](implicit HKT: Type.Ctor.Of[CtorValK[HKT]]): CtorValK[HKT] = new CtorValK[HKT] {
      val asUntyped: UntypedType = HKT.asUntyped
    }
  }

  implicit private val OptionCtor: Type.Ctor1[Option] = Type.Ctor1.of[Option]
  implicit private val ListCtor: Type.Ctor1[List] = Type.Ctor1.of[List]

  private def printed(tpe: ??): Data = Data(tpe.plainPrint)
  private def printedCtor1(ctor: Type.Ctor1[AnyK1]): Data = {
    implicit val Int: Type[Int] = Type.of[Int]
    Data(ctor.apply[Int].plainPrint)
  }
  private def none: Data = Data("<none>")

  def testUserCtorsOfEveryKind: Expr[Data] = {
    implicit val Int: Type[Int] = Type.of[Int]
    implicit val String: Type[String] = Type.of[String]
    val algCtor = CtorK2.of[Alg]
    val resCtor = CtorK2Rev.of[Res]
    val biCtor = CtorKK.of[BiAlg]
    val overBinary = CtorOverBinary.of[OverBinary]
    val overK1 = CtorOverK1.of[OverK1]
    implicit val Arity2Ctor: Type.Ctor2[Arity2] = Type.Ctor2.of[Arity2]
    implicit val HigherKinded1Ctor: Type.CtorK1[HigherKinded1] = Type.CtorK1.of[HigherKinded1]
    Expr(
      Data.map(
        "F[_[_], _]" -> Data.map(
          "apply" -> printed(algCtor.apply[Option, Int].as_??),
          "unapply" -> (algCtor.unapply(Type.of[Alg[List, String]]) match {
            case Some((f, a)) => Data.map("F" -> printedCtor1(f), "A" -> printed(a))
            case None         => none
          }),
          "unapply of a subtype" -> (algCtor.unapply(Type.of[AlgOfOptionInt]) match {
            case Some((f, a)) => Data.map("F" -> printedCtor1(f), "A" -> printed(a))
            case None         => none
          }),
          "unapply of another type" -> Data(algCtor.unapply(Type.of[Res[Int, Option]]).isDefined),
          "fromUntyped" -> printed(CtorK2.fromUntyped[Alg](algCtor.asUntyped).apply[List, String].as_??)
        ),
        "F[_, _[_]]" -> Data.map(
          "apply" -> printed(resCtor.apply[Int, Option].as_??),
          "unapply" -> (resCtor.unapply(Type.of[Res[String, List]]) match {
            case Some((a, f)) => Data.map("A" -> printed(a), "F" -> printedCtor1(f))
            case None         => none
          })
        ),
        "F[_[_], _[_]]" -> Data.map(
          "apply" -> printed(biCtor.apply[Option, List].as_??),
          "unapply" -> (biCtor.unapply(Type.of[BiAlg[List, Option]]) match {
            case Some((f, g)) => Data.map("F" -> printedCtor1(f), "G" -> printedCtor1(g))
            case None         => none
          })
        ),
        "F[_[_, _]]" -> Data.map(
          "apply" -> printed(overBinary.apply[Arity2].as_??),
          "unapply" -> (overBinary.unapply(Type.of[OverBinary[Either]]) match {
            case Some(g) => printed(g.apply[Int, String].as_??)
            case None    => none
          })
        ),
        "F[_[_[_]]]" -> Data.map(
          "apply" -> printed(overK1.apply[HigherKinded1].as_??),
          "unapply" -> (overK1.unapply(Type.of[OverK1[HigherKinded1]]) match {
            case Some(g) => Data(Type.CtorK1.fromUntyped[HigherKinded1](g).apply[Option].plainPrint)
            case None    => none
          })
        )
      )
    )
  }

  def testUserCtorsOfAliasesAndVariance: Expr[Data] = {
    implicit val Int: Type[Int] = Type.of[Int]
    val flip = CtorK2Rev.of[Aliases.Flip]
    val ignoring = CtorK2.of[Aliases.Ignoring]
    val variant = CtorVariant.of[Variant]
    Expr(
      Data.map(
        "alias reordering its parameters: apply" -> printed(flip.apply[Int, Option].as_??),
        "alias reordering its parameters: unapply" -> (flip.unapply(Type.of[Alg[List, String]]) match {
          case Some((a, f)) => Data.map("A" -> printed(a), "F" -> printedCtor1(f))
          case None         => none
        }),
        "alias ignoring a parameter: unapply" -> Data(ignoring.unapply(Type.of[Int]).isDefined),
        "variance: unapply" -> (variant.unapply(Type.of[Variant[Option, String]]) match {
          case Some((f, a)) => Data.map("F" -> Data(UntypedType.plainPrint(f)), "A" -> printed(a))
          case None         => none
        })
      )
    )
  }

  def testUserCtorsComposed: Expr[Data] =
    // a constructor read by one user constructor is an argument of another one
    CtorK2.of[Alg].unapply(Type.of[Alg[List, Int]]) match {
      case Some((f, _)) =>
        implicit val F: Type.Ctor1[AnyK1] = f
        Expr(Data(CtorKK.of[BiAlg].apply[AnyK1, Option].plainPrint))
      case None => Expr(none)
    }

  def testUserCtorsMisused: Expr[Data] = {
    def message(thunk: => Any): Data =
      try { hearth.fp.ignore(thunk); Data("<no error>") }
      catch { case e: HearthRequirementError => Data(e.description) }
    implicit val Int: Type[Int] = Type.of[Int]
    val algCtor = CtorK2.of[Alg]
    val int = UntypedType.fromTyped[Int]
    Expr(
      Data.map(
        "wrong number of arguments" -> message(Type.Ctor.applyArguments[Any](algCtor)(int)),
        "argument of a wrong kind" -> message(Type.Ctor.applyArguments[Any](algCtor)(int, int))
      )
    )
  }

  def testUserCtorsBounds: Expr[Data] = {
    implicit val Int: Type[Int] = Type.of[Int]
    implicit val String: Type[String] = Type.of[String]
    def message(thunk: => Any): Data =
      try { hearth.fp.ignore(thunk); Data("<no error>") }
      catch { case e: HearthRequirementError => Data(e.description) }
    val box = CtorValK.of[ValBox]
    val alias = CtorValK.of[Aliases.ValAlias]
    val string = UntypedType.fromTyped[String]
    Expr(
      Data.map(
        "apply within the bounds" -> printed(box.apply[Int, Option].as_??),
        "apply outside of the bounds" -> message(Type.Ctor.applyArguments[Any](box)(string, OptionCtor.asUntyped)),
        "alias: unapply within the bounds" -> printedOrNone(alias.unapply(Type.of[Alg[Option, Int]]).map(_._1)),
        "alias: unapply outside of the bounds" -> printedOrNone(alias.unapply(Type.of[Alg[Option, String]]).map(_._1))
      )
    )
  }

  private def printedOrNone(tpe: Option[??]): Data = tpe.fold(none)(printed)

  def testUserCtorsInQuotes: Expr[Data] = {
    implicit val G: CtorK2[Alg] = CtorK2.of[Alg]
    implicit val H: CtorKK[BiAlg] = CtorKK.of[BiAlg]
    usingUserCtors[Alg, BiAlg]
  }

  private def usingUserCtors[G[_[_], _], H[_[_], _[_]]](implicit G: CtorK2[G], H: CtorKK[H]): Expr[Data] = {
    implicit val Int: Type[Int] = Type.of[Int]
    val typeOf = Expr(Type.of[Either[G[Option, Int], H[Some, Option]]].plainPrint)
    val ofTypeParameter = Expr(CtorK2.of[G].apply[List, Int].plainPrint)
    val nested = Expr.quote {
      val inner: Option[H[Option, Some]] = None
      Expr.splice {
        val innerTypeOf = Expr(Type.of[H[Option, Some]].plainPrint)
        Expr.quote(Expr.splice(innerTypeOf) + " " + inner.isEmpty.toString)
      }
    }
    Expr.quote {
      val value: Option[G[Option, Int]] = None
      val lambda: H[List, List] => String = (_: H[List, List]) => "lambda"
      val anonymous = new ContainerK2[G] {
        def value: String = "anonymous class"
      }
      Data.map(
        "Type.of" -> Data(Expr.splice(typeOf)),
        "of a type parameter" -> Data(Expr.splice(ofTypeParameter)),
        "Expr.quote" -> Data(value.isEmpty),
        "lambda" -> Data(lambda.toString.nonEmpty),
        "anonymous class" -> Data(anonymous.value),
        "nested" -> Data(Expr.splice(nested))
      )
    }
  }
}
