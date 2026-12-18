package hearth
package examples
package proper_types

final case class OfKind[F[_]](value: F[Int])
final case class OfKinds[F[_], A](value: F[A])

object aliases {
  type StringOr[X] = Either[String, X]
}
