package hearth
package fp

/** On Scala 3 the [[DirectStyle.RunSafe]] of a [[DirectStyle.scope]] is passed by a context function, so a missing one
  * is reported by its `implicitNotFound` message - unlike on Scala 2, this parent of `RunSafe` brings no fallback into
  * its implicit scope.
  */
private[fp] trait RunSafeOutsideOfScope

/** Builds a [[DirectStyle.scope]]: `scope[F] { ... }`.
  *
  * @since 0.4.8
  */
final class ScopeBuilder[F[_]] {

  /** Runs `body`, in which [[DirectStyle.runSafe]] extracts values of `F[X]`.
    *
    * @since 0.4.8
    */
  def apply[A](body: DirectStyle.RunSafe[F] ?=> A)(using F: DirectStyle[F]): F[A] =
    F.scoped(runSafe => body(using runSafe))
}
