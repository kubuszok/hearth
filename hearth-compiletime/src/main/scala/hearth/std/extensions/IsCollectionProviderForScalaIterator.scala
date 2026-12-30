package hearth
package std
package extensions

/** Macro extension providing support for [[scala.collection.Iterator]] as a collection.
  *
  * Treats [[scala.collection.Iterator]][Item] as [[IsCollectionOf]][Iterator[Item], Item]. Converts to
  * [[scala.collection.Iterable]] by consuming the iterator into a [[List]], and iterates it directly in `foreach`. Uses
  * `Iterator`'s own [[scala.collection.Factory]]. Treats it as a type without smart constructors.
  *
  * Note: Iterators are consumed when converted to Iterable, so they can only be used once.
  *
  * @since 0.3.0
  */
final class IsCollectionProviderForScalaIterator extends StandardMacroExtension { loader =>

  override def extend(ctx: MacroCommons & StdExtensions): Unit = {
    import ctx.*

    IsCollection.registerProvider(new IsCollection.Provider {

      override def name: String = loader.getClass.getName

      private lazy val Iterator = Type.Ctor1.of[scala.collection.Iterator]

      private def isIterator[A, Item: Type](
          A: Type[A],
          toIterator: Expr[A] => Expr[scala.collection.Iterator[Item]]
      ): IsCollection[A] =
        Existential[IsCollectionOf[A, *], Item](new IsCollectionOf[A, Item] {
          override def asIterable(value: Expr[A]): Expr[Iterable[Item]] = Expr.quote {
            Expr.splice(toIterator(value)).toList
          }
          override def foreach(value: Expr[A])(f: Expr[Item] => Expr[Unit]): Expr[Unit] = Expr.quote {
            val iterator = Expr.splice(toIterator(value))
            while (iterator.hasNext) {
              val item = iterator.next()
              Expr.splice(f(Expr.quote(item)))
            }
          }
          override type CtorResult = A
          implicit override val CtorResult: Type[CtorResult] = A
          override def factory: Expr[scala.collection.Factory[Item, CtorResult]] = Expr.quote {
            scala.collection.Iterator.iterableFactory[Item].asInstanceOf[scala.collection.Factory[Item, A]]
          }
          override def build: CtorLikeOf[scala.collection.mutable.Builder[Item, CtorResult], A] =
            CtorLikeOf.PlainValue(
              (expr: Expr[scala.collection.mutable.Builder[Item, CtorResult]]) =>
                Expr.quote(Expr.splice(expr).result()),
              None
            )
        })

      // Cheap sound negative gate: everything this provider can match is <: Iterator[Any] (Iterator is covariant).
      private lazy val IteratorAny = Type.of[scala.collection.Iterator[Any]]
      override def mightMatch[A](tpe: Type[A]): Boolean = tpe <:< IteratorAny

      @scala.annotation.nowarn
      override def parse[A](tpe: Type[A]): ProviderResult[IsCollection[A]] = tpe match {
        case Iterator(item) =>
          import item.Underlying as Item
          implicit val A: Type[A] = tpe
          implicit val IteratorItem: Type[scala.collection.Iterator[Item]] = Iterator[Item]
          ProviderResult.Matched(isIterator[A, Item](tpe, _.upcast[scala.collection.Iterator[Item]]))
        case _ => skippedLazily(s"${tpe.prettyPrint} is not Iterator[_]")
      }
    })
  }
}
