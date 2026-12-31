package hearth

import hearth.data.Data
import hearth.examples.adapters.{AdapterConfig, AdapterShow, AdapterShowImpl, AdapterSubject}

/** Shared macro logic that the `@CrossMacro` entry points below (and in other files and modules) call. */
@CrossMacroBundle
private[hearth] trait CrossMacroFixturesBundle { this: MacroCommons =>

  def noParameters: Expr[Data] = Expr(Data("no parameters"))

  def typeParameters[A: Type, B: Type, C: Type]: Expr[Data] =
    Expr(Data.list(Data(Type[A].plainPrint), Data(Type[B].plainPrint), Data(Type[C].plainPrint)))

  def valueParameters[A: Type](value: Expr[A], label: Expr[String]): Expr[String] = {
    val typeName = Expr(Type[A].plainPrint)
    Expr.quote(Expr.splice(label) + ": " + Expr.splice(value).toString + " (" + Expr.splice(typeName) + ")")
  }

  def implicitConfig[A: Type](value: Expr[A])(config: Expr[AdapterConfig]): Expr[String] =
    Expr.quote(Expr.splice(value).toString + Expr.splice(config).separator + Expr.splice(value).toString)

  // The last parameter is called `c`, like the context of a Scala 2 bundle.
  def multipleParameterLists(a: Expr[Int])(b: Expr[String])(c: Expr[Boolean]): Expr[String] =
    Expr.quote(Expr.splice(a).toString + "/" + Expr.splice(b) + "/" + Expr.splice(c).toString)

  def byNameParameter(value: Expr[Int]): Expr[String] =
    Expr.quote("by-name " + Expr.splice(value).toString)

  def ctor1[F[_]](implicit F: Type.Ctor1[F]): Expr[Data] = {
    implicit val int: Type[Int] = Type.of[Int]
    Expr(Data(F[Int].plainPrint))
  }

  def ctor2[F[_, _]](implicit F: Type.Ctor2[F]): Expr[Data] = {
    implicit val int: Type[Int] = Type.of[Int]
    implicit val string: Type[String] = Type.of[String]
    Expr(Data(F[Int, String].plainPrint))
  }

  def ctorK1[Alg[_[_]]](implicit Alg: Type.CtorK1[Alg]): Expr[Data] = {
    implicit val option: Type.Ctor1[Option] = Type.Ctor1.of[Option]
    Expr(Data(Alg[Option].plainPrint))
  }

  def mixedKinds[F[_], A: Type, G[_, _]](implicit F: Type.Ctor1[F], G: Type.Ctor2[G]): Expr[Data] = {
    implicit val string: Type[String] = Type.of[String]
    Expr(Data.list(Data(F[A].plainPrint), Data(Type[A].plainPrint), Data(G[A, String].plainPrint)))
  }

  def resultSubtype[A: Type](prefix: Expr[String]): Expr[AdapterShowImpl[A]] = Expr.quote {
    new AdapterShowImpl[A] {
      def show(value: A): String = Expr.splice(prefix) + value.toString
    }
  }

  def overloadedInt(value: Expr[Int]): Expr[String] = Expr.quote("Int " + Expr.splice(value).toString)

  def overloadedString(value: Expr[String]): Expr[String] = Expr.quote("String " + Expr.splice(value))

  def phantomTypeParameter[A]: Expr[Data] = Expr(Data("phantom"))

  def unitResult: Expr[Unit] = Expr.quote(())

  def derivedShow[A: Type]: Expr[AdapterShowImpl[A]] = {
    val typeName = Expr(Type[A].plainPrint)
    Expr.quote {
      new AdapterShowImpl[A] {
        def show(value: A): String = Expr.splice(typeName) + "(" + value.toString + ")"
      }
    }
  }

  def describeReceiver[A: Type](receiver: Expr[A], label: Expr[String]): Expr[String] = {
    val typeName = Expr(Type[A].plainPrint)
    Expr.quote(Expr.splice(label) + ": " + Expr.splice(receiver).toString + " (" + Expr.splice(typeName) + ")")
  }

  def describeList[A: Type](list: Expr[List[A]]): Expr[String] = {
    val typeName = Expr(Type[A].plainPrint)
    Expr.quote(Expr.splice(list).mkString(", ") + " (" + Expr.splice(typeName) + ")")
  }

  def factoryResult[R: Type](factory: Expr[Any]): Expr[String] = {
    val typeName = Expr(Type[R].plainPrint)
    Expr.quote(Expr.splice(typeName) + " from " + Expr.splice(factory).toString.nonEmpty.toString)
  }

  def sumValues(label: Expr[String], values: VarArgs[Int]): Expr[String] = {
    implicit val int: Type[Int] = Type.of[Int]
    val description = Expr(
      values.toIterableOption.fold("passed as a sequence")(written => s"${written.size} written out")
    )
    val all = values.asSeqExpr
    Expr.quote(Expr.splice(label) + ": " + Expr.splice(all).sum.toString + " (" + Expr.splice(description) + ")")
  }

  def interpolate(context: Expr[StringContext], args: VarArgs[Any]): Expr[String] = {
    implicit val any: Type[Any] = Type.of[Any]
    val written = args.toIterableOption.getOrElse(Nil)
    val count = Expr(written.size)
    val all = VarArgs.from(written)
    Expr.quote(Expr.splice(context).s(Expr.splice(all)*) + " (" + Expr.splice(count).toString + " arguments)")
  }

  def argumentAsWritten[A: Type](value: Expr[A]): Expr[String] = Expr(value.plainPrint)

  def manyParameters[
      A1: Type,
      A2: Type,
      A3: Type,
      A4: Type,
      A5: Type,
      A6: Type,
      A7: Type,
      A8: Type,
      A9: Type,
      A10: Type,
      A11: Type,
      A12: Type,
      A13: Type,
      A14: Type,
      A15: Type,
      A16: Type,
      A17: Type,
      A18: Type,
      A19: Type,
      A20: Type,
      A21: Type,
      A22: Type
  ](
      a1: Expr[A1],
      a2: Expr[A2],
      a3: Expr[A3],
      a4: Expr[A4],
      a5: Expr[A5],
      a6: Expr[A6],
      a7: Expr[A7],
      a8: Expr[A8],
      a9: Expr[A9],
      a10: Expr[A10],
      a11: Expr[A11],
      a12: Expr[A12],
      a13: Expr[A13],
      a14: Expr[A14],
      a15: Expr[A15],
      a16: Expr[A16],
      a17: Expr[A17],
      a18: Expr[A18],
      a19: Expr[A19],
      a20: Expr[A20],
      a21: Expr[A21],
      a22: Expr[A22]
  ): Expr[String] = {
    val typeNames = Expr(
      Type[A1].plainPrint + ", " + Type[A2].plainPrint + ", " + Type[A3].plainPrint + ", " + Type[
        A4
      ].plainPrint + ", " + Type[A5].plainPrint + ", " + Type[A6].plainPrint + ", " + Type[A7].plainPrint + ", " + Type[
        A8
      ].plainPrint + ", " + Type[A9].plainPrint + ", " + Type[A10].plainPrint + ", " + Type[
        A11
      ].plainPrint + ", " + Type[A12].plainPrint + ", " + Type[A13].plainPrint + ", " + Type[
        A14
      ].plainPrint + ", " + Type[A15].plainPrint + ", " + Type[A16].plainPrint + ", " + Type[
        A17
      ].plainPrint + ", " + Type[A18].plainPrint + ", " + Type[A19].plainPrint + ", " + Type[
        A20
      ].plainPrint + ", " + Type[A21].plainPrint + ", " + Type[A22].plainPrint
    )
    Expr.quote(
      List(
        Expr.splice(a1).toString,
        Expr.splice(a2).toString,
        Expr.splice(a3).toString,
        Expr.splice(a4).toString,
        Expr.splice(a5).toString,
        Expr.splice(a6).toString,
        Expr.splice(a7).toString,
        Expr.splice(a8).toString,
        Expr.splice(a9).toString,
        Expr.splice(a10).toString,
        Expr.splice(a11).toString,
        Expr.splice(a12).toString,
        Expr.splice(a13).toString,
        Expr.splice(a14).toString,
        Expr.splice(a15).toString,
        Expr.splice(a16).toString,
        Expr.splice(a17).toString,
        Expr.splice(a18).toString,
        Expr.splice(a19).toString,
        Expr.splice(a20).toString,
        Expr.splice(a21).toString,
        Expr.splice(a22).toString
      ).mkString(", ") + " (" + Expr.splice(typeNames) + ")"
    )
  }

  @scala.annotation.nowarn("msg=never used|unused local")
  def withSuppressedWarning: Expr[Data] = {
    val notUsed = 1
    Expr(Data("suppressed"))
  }

  // Not an entry point: it does not return an Expr.
  def helper(value: String): String = value
}

// Entry points in the same file as the bundle trait.
object CrossMacroFixtures {

  @CrossMacro
  def noParameters: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.noParameters)

  @CrossMacro
  def typeParameters[A, B, C]: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.typeParameters[A, B, C])

  @CrossMacro
  def valueParameters[A](value: A, label: String): String =
    CrossMacroBundle[CrossMacroFixturesBundle](_.valueParameters[A](value, label))

  @CrossMacro
  def implicitConfig[A](value: A)(implicit config: AdapterConfig): String =
    CrossMacroBundle[CrossMacroFixturesBundle](_.implicitConfig[A](value)(config))

  @CrossMacro
  def multipleParameterLists(a: Int)(b: String)(c: Boolean): String =
    CrossMacroBundle[CrossMacroFixturesBundle](_.multipleParameterLists(a)(b)(c))

  @CrossMacro
  def byNameParameter(value: => Int): String = CrossMacroBundle[CrossMacroFixturesBundle](_.byNameParameter(value))

  @CrossMacro
  def ctor1[F[_]]: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.ctor1[F])

  @CrossMacro
  def ctor2[F[_, _]]: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.ctor2[F])

  @CrossMacro
  def ctorK1[Alg[_[_]]]: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.ctorK1[Alg])

  @CrossMacro
  def mixedKinds[F[_], A, G[_, _]]: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.mixedKinds[F, A, G])

  @CrossMacro
  def resultSubtype[A](prefix: String): AdapterShow[A] =
    CrossMacroBundle[CrossMacroFixturesBundle](_.resultSubtype[A](prefix))

  @CrossMacro
  def overloaded(value: Int): String = CrossMacroBundle[CrossMacroFixturesBundle](_.overloadedInt(value))

  @CrossMacro
  def overloaded(value: String): String = CrossMacroBundle[CrossMacroFixturesBundle](_.overloadedString(value))

  @CrossMacro
  def phantomTypeParameter[A]: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.phantomTypeParameter[A])

  // Without parameters and returning `Unit`, which `-Xlint:nullary-unit` reports unless it is a macro.
  @CrossMacro
  def unitResult: Unit = CrossMacroBundle[CrossMacroFixturesBundle](_.unitResult)

  def notGenerated: String = "methods without @CrossMacro are left alone"

  @CrossMacro
  def sumValues(label: String, values: Int*): String =
    CrossMacroBundle[CrossMacroFixturesBundle](_.sumValues(label, values))

  @CrossMacro
  def otherTypeArguments[A, B]: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.typeParameters[B, A, Int])

  @CrossMacro
  def factoryResult[R](factory: () => R): String =
    CrossMacroBundle[CrossMacroFixturesBundle](_.factoryResult[R](factory))

  @CrossMacro
  def factoryResult[A, R](factory: A => R): String =
    CrossMacroBundle[CrossMacroFixturesBundle](_.factoryResult[R](factory))

  @CrossMacro
  def argumentAsWritten[A](value: A): String =
    CrossMacroBundle[CrossMacroFixturesBundle](_.argumentAsWritten[A](value))

  implicit class AdapterReceiverOps[A](private val value: A) {

    @CrossMacro
    def describeReceiver(label: String): String =
      CrossMacroBundle[CrossMacroFixturesBundle](_.describeReceiver[A](value, label))

    def notAnEntryPoint: String = "other members of the implicit class stay"
  }

  @CrossMacro
  def manyParameters[
      A1,
      A2,
      A3,
      A4,
      A5,
      A6,
      A7,
      A8,
      A9,
      A10,
      A11,
      A12,
      A13,
      A14,
      A15,
      A16,
      A17,
      A18,
      A19,
      A20,
      A21,
      A22
  ](
      a1: A1,
      a2: A2,
      a3: A3,
      a4: A4,
      a5: A5,
      a6: A6,
      a7: A7,
      a8: A8,
      a9: A9,
      a10: A10,
      a11: A11,
      a12: A12,
      a13: A13,
      a14: A14,
      a15: A15,
      a16: A16,
      a17: A17,
      a18: A18,
      a19: A19,
      a20: A20,
      a21: A21,
      a22: A22
  ): String =
    CrossMacroBundle[CrossMacroFixturesBundle](
      _.manyParameters[
        A1,
        A2,
        A3,
        A4,
        A5,
        A6,
        A7,
        A8,
        A9,
        A10,
        A11,
        A12,
        A13,
        A14,
        A15,
        A16,
        A17,
        A18,
        A19,
        A20,
        A21,
        A22
      ](a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22)
    )

  @CrossMacro
  def withSuppressedWarning: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.withSuppressedWarning)

  // The receiver is only syntax (`AdapterSubject.derivedFor[A]`), so it is not passed.
  implicit class AdapterCompanionOps(private val companion: AdapterSubject.type) {

    @CrossMacro
    def derivedFor[A]: AdapterShow[A] = CrossMacroBundle[CrossMacroFixturesBundle](_.derivedShow[A])
  }

  implicit class AdapterListOps[A](private val list: List[A]) extends AnyVal {

    @CrossMacro
    def describeList: String = CrossMacroBundle[CrossMacroFixturesBundle](_.describeList[A](list))
  }

  implicit class AdapterInterpolator(private val context: StringContext) {

    @CrossMacro
    def adapt(args: Any*): String = CrossMacroBundle[CrossMacroFixturesBundle](_.interpolate(context, args))
  }
}

// Variant, to check that the class's type parameters are in scope of the selection.
final class CrossMacroGenericHolder[+A] {

  @CrossMacro
  def withOwn[B, C]: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.typeParameters[A, B, C])
}

// The blackbox entry points of an object whose other entry points are whitebox.
trait CrossMacroBlackboxPart {

  @CrossMacro
  def blackboxResult: Any = CrossMacroBundle[CrossMacroFixturesBundle](_.noParameters)
}

object CrossMacroWhiteboxFixtures extends CrossMacroBlackboxPart {

  @CrossMacro
  def whiteboxResult[A, B, C]: Any = CrossMacroBundle[CrossMacroFixturesBundle].whitebox(_.typeParameters[A, B, C])
}

// Mixed into companion objects, for implicit scope.
trait CrossMacroCompanionCompat {

  @CrossMacro
  implicit def derived[A]: AdapterShow[A] = CrossMacroBundle[CrossMacroFixturesBundle](_.derivedShow[A])
}
