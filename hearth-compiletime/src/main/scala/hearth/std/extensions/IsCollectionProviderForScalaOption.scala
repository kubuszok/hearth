package hearth
package std
package extensions

/** Macro extension providing support for [[scala.Option]] as an at-most-1-element collection.
  *
  * Treats [[scala.Option]][Item] as [[IsCollectionOf]][Option[Item], Item]. Converts to [[scala.collection.Iterable]]
  * using `toList`. Uses `List`'s own [[scala.collection.Factory]] to collect items, and a smart constructor
  * ([[CtorLikeOf.EitherStringOrValue]]) that validates the list contains at most 1 element.
  *
  * Does not match [[scala.Some]] (it cannot be empty).
  *
  * @since 0.3.0
  */
final class IsCollectionProviderForScalaOption extends StandardMacroExtension { loader =>

  @scala.annotation.nowarn
  override def extend(ctx: MacroCommons & StdExtensions): Unit = {
    import ctx.*

    IsCollection.registerProvider(new IsCollection.Provider {

      override def name: String = loader.getClass.getName

      private lazy val Option = Type.Ctor1.of[scala.Option]
      private lazy val Some = Type.Ctor1.of[scala.Some]
      private lazy val ListType = Type.Ctor1.of[List]
      private lazy val BuilderType = Type.Ctor2.of[scala.collection.mutable.Builder]

      private def isOption[A: Type, Item: Type](
          toOption: Expr[A] => Expr[scala.Option[Item]],
          fromOption: Expr[scala.Option[Item]] => Expr[A]
      ): IsCollection[A] = {
        implicit val listItemType: Type[List[Item]] = ListType[Item]
        implicit val builderType: Type[scala.collection.mutable.Builder[Item, List[Item]]] =
          BuilderType[Item, List[Item]]

        Existential[IsCollectionOf[A, *], Item](new IsCollectionOf[A, Item] {
          override def asIterable(value: Expr[A]): Expr[Iterable[Item]] = Expr.quote {
            Expr.splice(toOption(value)).toList
          }
          // `scala.Some` fully qualified: the provider shadows `Some` with its `Type.Ctor1.of[scala.Some]` above.
          override def sizeHintForBuilder(value: Expr[A]): Option[Expr[Int]] = scala.Some(Expr.quote {
            if (Expr.splice(toOption(value)).isDefined) 1 else 0
          })
          override def foreach(value: Expr[A])(f: Expr[Item] => Expr[Unit]): Expr[Unit] = Expr.quote {
            val option = Expr.splice(toOption(value))
            if (option.isDefined) {
              val item = option.get
              Expr.splice(f(Expr.quote(item)))
            }
          }
          // CtorResult is List[Item] so the smart constructor can validate element count.
          override type CtorResult = List[Item]
          implicit override val CtorResult: Type[CtorResult] = listItemType
          override def factory: Expr[scala.collection.Factory[Item, CtorResult]] = Expr.quote {
            List.iterableFactory[Item]
          }
          override def build: CtorLikeOf[scala.collection.mutable.Builder[Item, CtorResult], A] =
            CtorLikeOf.EitherStringOrValue(
              (builder: Expr[scala.collection.mutable.Builder[Item, List[Item]]]) =>
                Expr.quote {
                  val list = Expr.splice(builder).result()
                  if (list.lengthIs <= 1)
                    Right(Expr.splice(Expr.quote(list.headOption).asInstanceOf[Expr[A]]))
                  else Left("Expected at most 1 element for Option, got " + list.size)
                },
              None
            )
        })
      }

      // Cheap sound negative gate: everything this provider can match is <: Option[Any] (Option is covariant).
      private lazy val OptionAny = Type.of[scala.Option[Any]]
      override def mightMatch[A](tpe: Type[A]): Boolean = tpe <:< OptionAny

      override def parse[A](tpe: Type[A]): ProviderResult[IsCollection[A]] = tpe match {
        case Some(_)                                                 => skippedLazily("Some[_] cannot be empty")
        case Option(item) if !(item.Underlying =:= Type.of[Nothing]) =>
          import item.Underlying as Item
          implicit val A: Type[A] = tpe
          implicit val OptionItem: Type[scala.Option[Item]] = Option[Item]
          ProviderResult.Matched(isOption[A, Item](_.upcast[scala.Option[Item]], _.upcast[A]))
        case _ => skippedLazily(s"${tpe.prettyPrint} is not Option[_]")
      }
    })
  }
}
