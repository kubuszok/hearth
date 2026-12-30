package hearth
package std
package extensions

/** Macro extension providing support for [[String]] as a collection of [[Char]].
  *
  * Treats [[String]] as [[IsCollectionOf]][String, Char]. Converts to [[scala.collection.Iterable]] by wrapping in
  * [[scala.collection.immutable.WrappedString]], iterates it by index in `foreach`, and uses the standard library's
  * `Factory.stringFactory`. Treats it as a type without smart constructors.
  *
  * @since 0.3.0
  */
final class IsCollectionProviderForString extends StandardMacroExtension { loader =>

  @scala.annotation.nowarn
  override def extend(ctx: MacroCommons & StdExtensions): Unit = {
    import ctx.*

    IsCollection.registerProvider(new IsCollection.Provider {

      override def name: String = loader.getClass.getName

      private lazy val StringType = Type.of[String]
      private lazy val Char = Type.of[Char]

      private def isString[A](A: Type[A]): IsCollection[A] =
        Existential[IsCollectionOf[A, *], Char](new IsCollectionOf[A, Char] {
          override def asIterable(value: Expr[A]): Expr[Iterable[Char]] = Expr.quote {
            new scala.collection.immutable.WrappedString(Expr.splice(value).asInstanceOf[String])
          }
          override def sizeHintForBuilder(value: Expr[A]): Option[Expr[Int]] = Some(Expr.quote {
            Expr.splice(value).asInstanceOf[String].length
          })
          override def foreach(value: Expr[A])(f: Expr[Char] => Expr[Unit]): Expr[Unit] = Expr.quote {
            val string = Expr.splice(value).asInstanceOf[String]
            var index = 0
            while (index < string.length) {
              val item = string.charAt(index)
              Expr.splice(f(Expr.quote(item)))
              index += 1
            }
          }
          override type CtorResult = A
          implicit override val CtorResult: Type[CtorResult] = A
          override def factory: Expr[scala.collection.Factory[Char, CtorResult]] = Expr.quote {
            scala.collection.Factory.stringFactory.asInstanceOf[scala.collection.Factory[Char, A]]
          }
          override def build: CtorLikeOf[scala.collection.mutable.Builder[Char, CtorResult], A] =
            CtorLikeOf.PlainValue(
              (expr: Expr[scala.collection.mutable.Builder[Char, CtorResult]]) =>
                Expr.quote(Expr.splice(expr).result()),
              None
            )
        })(using Char)

      // Cheap sound negative gate: the provider matches only =:= String, and =:= implies <:<.
      override def mightMatch[A](tpe: Type[A]): Boolean = tpe <:< StringType

      override def parse[A](tpe: Type[A]): ProviderResult[IsCollection[A]] = tpe match {
        case _ if tpe =:= StringType => ProviderResult.Matched(isString(tpe))
        case _                       => skippedLazily(s"${tpe.prettyPrint} is not =:= String")
      }
    })
  }
}
