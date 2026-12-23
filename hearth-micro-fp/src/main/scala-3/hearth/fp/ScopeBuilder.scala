package hearth
package fp

/** The [[DirectStyle.RunSafe]] of the innermost [[DirectStyle.scope]] of `F`, which [[DirectStyle.runSafe]] uses.
  *
  * @since 0.4.8
  */
@scala.annotation.implicitNotFound(
  "runSafe(...), and any method taking an implicit DirectStyleScope[F], can only be used inside DirectStyle.scope[F] { ... } (or MIO.scope { ... }) with the same F, found none for ${F}"
)
final class DirectStyleScope[-F[_]](runSafe: DirectStyle.RunSafe[F]) {

  /** Extracts `value` - `F` is contravariant, so a scope of `Option` also extracts a `Some[A]`, whose `F` is inferred
    * as `Some`.
    */
  def run[A](value: => F[A]): A = runSafe(value)
}

/** Builds a [[DirectStyle.scope]]: `scope[F] { ... }`.
  *
  * @since 0.4.8
  */
final class ScopeBuilder[F[_]] {

  /** Runs `body`, in which [[DirectStyle.runSafe]] extracts values of `F[X]`.
    *
    * @since 0.4.8
    */
  def apply[A](body: DirectStyleScope[F] ?=> A)(using F: DirectStyle[F]): F[A] =
    F.scoped(runSafe => body(using new DirectStyleScope[F](runSafe)))
}
