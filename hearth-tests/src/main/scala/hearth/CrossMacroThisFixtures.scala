package hearth

import hearth.data.Data

/** Macro logic called by entry points that pass `this` of their class, trait or object. */
@CrossMacroBundle
private[hearth] trait CrossMacroThisBundle { this: MacroCommons & CrossMacroHelpers =>

  def addValue[A: Type, B: Type, C: Type](
      builder: Expr[CrossMacroBuilder[A, B, C]],
      value: Expr[Any]
  ): Expr[CrossMacroBuilder[A, B, C]] =
    Expr.quote(Expr.splice(builder).add(Expr.splice(value)))

  def describeWithConfig[A: Type, B: Type, C: Type](
      builder: Expr[CrossMacroBuilder[A, B, C]],
      config: Expr[hearth.examples.adapters.AdapterConfig]
  ): Expr[String] = {
    val typeNames = Expr(Type[A].plainPrint + ", " + Type[B].plainPrint + ", " + Type[C].plainPrint)
    Expr.quote(
      Expr.splice(builder).values.mkString(Expr.splice(config).separator) + " (" + Expr.splice(typeNames) + ")"
    )
  }

  // Declares supertypes of what the entry points pass; the trees (and their types) are what the entry points passed.
  def describeThroughSupertypes(holder: Expr[CrossMacroValues], value: Expr[Any]): Expr[String] = {
    // `this` can have a singleton type (`b.type` for a val, or the inline proxy of `this` on Scala 3).
    def widened[A](expr: Expr[A]): String = {
      val untyped = UntypedType.fromTyped(using expr.tpe)
      val applied = UntypedType.applyTypeArgs(UntypedType.typeConstructor(untyped), UntypedType.typeArguments(untyped))
      UntypedType.toTyped[Any](applied).plainPrint
    }
    val typeNames = Expr(widened(holder) + " / " + widened(value))
    Expr.quote(
      Expr.splice(typeNames) + ": " + Expr.splice(holder).values.size.toString + " values, " +
        Expr.splice(value).toString
    )
  }

  def describeBuilder[A: Type, B: Type, C: Type](
      builder: Expr[CrossMacroBuilder[A, B, C]],
      label: Expr[String]
  ): Expr[String] = {
    val typeNames = Expr(Type[A].plainPrint + ", " + Type[B].plainPrint + ", " + Type[C].plainPrint)
    Expr.quote(
      Expr.splice(label) + ": " + Expr.splice(builder).values.mkString(",") + " (" + Expr.splice(typeNames) + ")"
    )
  }

  def describeWide[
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
      holder: Expr[CrossMacroWideHolder[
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
      ]]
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
    Expr.quote(Expr.splice(holder).name + " (" + Expr.splice(typeNames) + ")")
  }

  def describeTrait[X: Type](holder: Expr[CrossMacroThisTrait[X]]): Expr[String] = {
    val typeName = Expr(Type[X].plainPrint)
    Expr.quote(Expr.splice(holder).name + " of " + Expr.splice(typeName))
  }

  def describeNamed[X: Type](holder: Expr[CrossMacroNamed]): Expr[String] = {
    val typeName = Expr(Type[X].plainPrint)
    Expr.quote(Expr.splice(holder).name + " of " + Expr.splice(typeName))
  }

  def describeObject(holder: Expr[CrossMacroThisObject.type]): Expr[String] =
    Expr.quote(Expr.splice(holder).name)

  def describeConfig[F[_, _], A: Type, B: Type](config: Expr[CrossMacroConfig[F, A, B]])(implicit
      F: Type.Ctor2[F]
  ): Expr[String] = {
    implicit val int: Type[Int] = Type.of[Int]
    val typeNames = Expr(F[Int, Int].plainPrint + ": " + Type[A].plainPrint + " -> " + Type[B].plainPrint)
    Expr.quote(Expr.splice(config).name + " " + Expr.splice(typeNames))
  }

  def answerFromHelpers: Expr[Data] = answer
}

/** An immutable builder whose type parameters are its configuration, like DSLs that read the object their macro is
  * called on.
  */
trait CrossMacroValues {
  def values: List[Any]
}

final class CrossMacroBuilder[A, B, C](val values: List[Any]) extends CrossMacroValues {

  def add(value: Any): CrossMacroBuilder[A, B, C] = new CrossMacroBuilder[A, B, C](values :+ value)

  @CrossMacro
  def withValue(value: Any): CrossMacroBuilder[A, B, C] =
    CrossMacroBundle[CrossMacroThisBundle](_.addValue[A, B, C](this, value))

  @CrossMacro
  def describe(label: String): String = CrossMacroBundle[CrossMacroThisBundle](_.describeBuilder[A, B, C](this, label))

  @CrossMacro
  def describeSupertypes[V](value: V): String =
    CrossMacroBundle[CrossMacroThisBundle](_.describeThroughSupertypes(this, value))

  // The only parameter list is implicit, so `this` goes into it.
  @CrossMacro
  def describeWithConfig(implicit config: hearth.examples.adapters.AdapterConfig): String =
    CrossMacroBundle[CrossMacroThisBundle](_.describeWithConfig[A, B, C](this, config))
}

final class CrossMacroWideHolder[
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
](val name: String) {

  @CrossMacro
  def describe: String = CrossMacroBundle[CrossMacroThisBundle](
    _.describeWide[A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20, A21, A22](
      this
    )
  )
}

trait CrossMacroThisTrait[X] {

  def name: String

  @CrossMacro
  def describeThis: String = CrossMacroBundle[CrossMacroThisBundle](_.describeTrait[X](this))
}

trait CrossMacroNamed {

  def name: String
}

// `this` is a `CrossMacroNamed` only through the self-type.
trait CrossMacroSelfTypedHolder[X] { this: CrossMacroNamed =>

  @CrossMacro
  def describeNamed: String = CrossMacroBundle[CrossMacroThisBundle](_.describeNamed[X](this))
}

object CrossMacroThisObject {

  val name: String = "object holder"

  @CrossMacro
  def describeThis: String = CrossMacroBundle[CrossMacroThisBundle](_.describeObject(this))
}

final case class CrossMacroConfig[F[_, _], A, B](name: String)

// A mix-in for companions, whose entry point's parameter is typed with the trait's own alias.
trait CrossMacroAliasSupport[F[_, _]] {

  type Cfg[A, B] = CrossMacroConfig[F, A, B]

  @CrossMacro
  def describeConfig[A, B](config: Cfg[A, B]): String =
    CrossMacroBundle[CrossMacroThisBundle](_.describeConfig[F, A, B](config))
}

object CrossMacroAliasApi extends CrossMacroAliasSupport[Either]

/** Mixed into the generated bundle classes of `CrossMacroThisBundle` through its self-type. */
private[hearth] trait CrossMacroHelpers { this: MacroCommons =>

  def answer: Expr[Data] = Expr(Data("from helpers"))
}

object CrossMacroSelfTypeApi {

  @CrossMacro
  def answer: Data = CrossMacroBundle[CrossMacroThisBundle](_.answerFromHelpers)
}
