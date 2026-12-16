package hearth
package examples

object localparams {

  sealed trait Shape[A]
  object Shape {
    case class One[A](value: A, label: String) extends Shape[A]
    case class OnlyInt(value: Int) extends Shape[Int]
    case class Empty[A]() extends Shape[A]
    object Nested { case class Two[A](first: A, second: A) extends Shape[A] }
  }

  case class Pair[A](first: A, second: A)

  trait Getter[A] { def get: A }
}
