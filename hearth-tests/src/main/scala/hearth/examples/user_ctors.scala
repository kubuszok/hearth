package hearth
package examples
package userctors

/** Kinds that Hearth has no built-in `Type.CtorN` for, used to test user-defined type constructors. */
trait Alg[F[_], A] // F[_[_], _]
trait Res[A, F[_]] // F[_, _[_]]
trait BiAlg[F[_], G[_]] // F[_[_], _[_]]
trait OverBinary[F[_, _]] // F[_[_, _]]
trait OverK1[F[_[_]]] // F[_[_[_]]]
trait Variant[F[+_], -A] // variance of both parameters

class AlgOfOptionInt extends Alg[Option, Int]

/** A constructor with a bounded parameter. */
trait ValBox[A <: AnyVal, F[_]]

object Aliases {
  type ValAlias[A <: AnyVal, F[_]] = Alg[F, A]
  // F[_, _[_]], so it is a constructor of a different kind than Alg
  type Flip[A, F[_]] = Alg[F, A]
  type Ignoring[F[_], A] = Int
}

/** Another constructor of the kind of [[Alg]], to tell apart which evidence was used. */
trait OtherAlg[F[_], A]

/** A static label of the kind of [[Alg]], for a constructor known only while the macro runs. */
sealed trait AnyAlgLabel[F[_], A]
