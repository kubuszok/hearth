package hearth

import hearth.data.Data
import hearth.examples.adapters.{AdapterConfig, AdapterShow, AdapterShowImpl}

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
