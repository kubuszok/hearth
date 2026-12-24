package hearth
package std
package extensions

/** Macro extension providing support for Scala options.
  *
  * Supports all Scala [[scala.Option]]. Treats them as types without smart constructors.
  *
  * @since 0.3.0
  */
final class IsOptionProviderForScalaOption extends StandardMacroExtension { loader =>

  override def extend(ctx: MacroCommons & StdExtensions): Unit = {
    import ctx.*

    IsOption.registerProvider(new IsOption.Provider {

      override def name: String = loader.getClass.getName

      private lazy val Option = Type.Ctor1.of[scala.Option]
      private lazy val Some = Type.Ctor1.of[scala.Some]

      private def isOption[A: Type, Item: Type](
          toOption: Expr[A] => Expr[Option[Item]],
          fromOption: Expr[Option[Item]] => Expr[A]
      ): IsOption[A] =
        Existential[IsOptionOf[A, *], Item](new IsOptionOf[A, Item] {
          override val empty: Expr[A] =
            fromOption(Expr.quote(scala.Option.empty[Item])) // FIXME: Expr(None) is not compiling
          override def of(value: Expr[Item]): Expr[A] =
            fromOption(Expr.quote(scala.Some(Expr.splice(value))))
          override def fold[B: Type](option: Expr[A])(onEmpty: Expr[B], onSome: Expr[Item] => Expr[B]): Expr[B] =
            Expr.quote {
              Expr
                .splice(toOption(option))
                .fold[B](Expr.splice(onEmpty))(Expr.splice(LambdaBuilder.of1[Item]("item").buildWith(onSome)))
            }
          override def getOrElse(option: Expr[A])(default: Expr[Item]): Expr[Item] =
            Expr.quote(Expr.splice(toOption(option)).getOrElse(Expr.splice(default)))
          override def orElse(option: Expr[A])(default: Expr[A]): Expr[A] =
            fromOption(Expr.quote(Expr.splice(toOption(option)).orElse(Expr.splice(toOption(default)))))
        })

      // Cheap sound negative gate: everything this provider can match is <: Option[Any] (Option is covariant).
      private lazy val OptionAny = Type.of[scala.Option[Any]]
      // On Scala 3 each `Type.of` call unpickles its type again, and `parse` runs for every field of every type.
      private lazy val NothingType = Type.of[Nothing]
      override def mightMatch[A](tpe: Type[A]): Boolean = tpe <:< OptionAny

      @scala.annotation.nowarn
      override def parse[A](tpe: Type[A]): ProviderResult[IsOption[A]] = tpe match {
        case Some(_) => skippedLazily("Some[_] cannot be empty")
        case Option(item)
            if !(item.Underlying =:= NothingType) /* Nothing is a special case, cannot be of something */ =>
          import item.Underlying as Item
          implicit val A: Type[A] = tpe
          implicit val OptionItem: Type[Option[Item]] = Option[Item]
          ProviderResult.Matched(isOption[A, Item](_.upcast[Option[Item]], _.upcast[A]))
        case _ => skippedLazily(s"${tpe.prettyPrint} is not Option[_]")
      }
    })
  }
}
