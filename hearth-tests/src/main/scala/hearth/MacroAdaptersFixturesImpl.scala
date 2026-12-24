package hearth

import hearth.data.Data
import hearth.examples.adapters.{AdapterConfig, AdapterShowImpl}

/** Shared macro logic that `@MacroAdapters` entry points forward to (see `MacroAdaptersFixtures` on each platform). */
trait MacroAdaptersFixturesImpl { this: MacroCommons =>

  def noParameters: Expr[Data] = Expr(Data("no parameters"))

  def typeParameters[A: Type, B: Type, C: Type]: Expr[Data] =
    Expr(Data.list(Data(Type[A].plainPrint), Data(Type[B].plainPrint), Data(Type[C].plainPrint)))

  def valueParameters[A: Type](value: Expr[A], label: Expr[String]): Expr[String] = {
    val typeName = Expr(Type[A].plainPrint)
    Expr.quote(Expr.splice(label) + ": " + Expr.splice(value).toString + " (" + Expr.splice(typeName) + ")")
  }

  def implicitConfig[A: Type](value: Expr[A], config: Expr[AdapterConfig]): Expr[String] =
    Expr.quote(Expr.splice(value).toString + Expr.splice(config).separator + Expr.splice(value).toString)

  def multipleParameterLists(a: Expr[Int], b: Expr[String], c: Expr[Boolean]): Expr[String] =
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

  def swapped[X: Type, Y: Type](x: Expr[X], y: Expr[Y]): Expr[String] = {
    val typeNames = Expr(Type[X].plainPrint + ", " + Type[Y].plainPrint)
    Expr.quote(Expr.splice(x).toString + "/" + Expr.splice(y).toString + " (" + Expr.splice(typeNames) + ")")
  }

  def curried(a: Expr[Int])(b: Expr[String]): Expr[String] =
    Expr.quote(Expr.splice(a).toString + " then " + Expr.splice(b))

  def factoryResult[R: Type](factory: Expr[Any]): Expr[String] = {
    val typeName = Expr(Type[R].plainPrint)
    Expr.quote(Expr.splice(typeName) + " from " + Expr.splice(factory).toString.nonEmpty.toString)
  }

  def sumValues(label: Expr[String], values: VarArgs[Int]): Expr[String] = {
    implicit val int: Type[Int] = Type.of[Int]
    val description = Expr(
      values.toIterableOption.fold("passed as a sequence")(written => s"${written.size} written out")
    )
    val all = values.toSeqExpr
    Expr.quote(Expr.splice(label) + ": " + Expr.splice(all).sum.toString + " (" + Expr.splice(description) + ")")
  }

  def interpolate(context: Expr[StringContext], args: VarArgs[Any]): Expr[String] = {
    implicit val any: Type[Any] = Type.of[Any]
    val written = args.toIterableOption.getOrElse(Nil)
    val count = Expr(written.size)
    val all = VarArgs.from(written)
    Expr.quote(Expr.splice(context).s(Expr.splice(all)*) + " (" + Expr.splice(count).toString + " arguments)")
  }
}
