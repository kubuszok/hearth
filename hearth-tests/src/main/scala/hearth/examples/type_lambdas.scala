package hearth
package examples
package typelambdas

/** Stands for the type constructor a type lambda should abstract over, like `F` in `[F[_]] =>> Alg[F]`. */
sealed trait MarkerK[A]

/** Stands for the proper type a type lambda should abstract over, like `A` in `[A] =>> Map[String, A]`. */
sealed trait Marker

/** Another proper-type marker, for lambdas with 2 parameters. */
sealed trait Marker2

/** An `EitherT`-like monad transformer (no cats dependency). */
final case class EitherTLike[F[_], E, A](value: F[Either[E, A]])

/** Type class over algebras of kind `(* -> *) -> *`, like cats-tagless' `FunctorK`. */
trait AlgTC[Alg[_[_]]] {
  def name: String
}
object AlgTC {

  type EitherTOfStringInt[F[_]] = EitherTLike[F, String, Int]

  implicit val eitherTOfStringInt: AlgTC[EitherTOfStringInt] = new AlgTC[EitherTOfStringInt] {
    def name: String = "AlgTC[[F[_]] =>> EitherTLike[F, String, Int]]"
  }
}

/** Any algebra, only to name `AlgTC[...]` and then replace its type argument. */
trait AnyAlg[F[_]]

/** Type class over type constructors of kind `* -> *`, like `Functor`. */
trait CtorTC[F[_]] {
  def name: String
}
object CtorTC {

  type StringMap[A] = Map[String, A]

  implicit val stringMap: CtorTC[StringMap] = new CtorTC[StringMap] {
    def name: String = "CtorTC[[A] =>> Map[String, A]]"
  }
}
