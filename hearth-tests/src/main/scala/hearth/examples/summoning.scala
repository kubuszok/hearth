package hearth
package examples
package summoning

trait Encoder[A] {
  def encode(value: A): String
}
object Encoder {

  implicit val int: Encoder[Int] = new Encoder[Int] {
    def encode(value: Int): String = s"int:$value"
  }

  implicit def list[A](implicit item: Encoder[A]): Encoder[List[A]] = new Encoder[List[A]] {
    def encode(value: List[A]): String = value.map(item.encode).mkString("[", ",", "]")
  }
}

/** A covariant type class: a placeholder `Decoder[B & Marker]` conforms to any `Decoder[C]` with `C >: B & Marker`. */
trait Decoder[+A] {
  def decode(value: String): A
}

/** A type class whose auto-derivation (`hearth.typed.DescribeAuto.derived`) is meant to be imported. */
trait Describe[A] {
  def describe(value: A): String
}
object Describe {

  def const[A](description: String): Describe[A] = new Describe[A] {
    def describe(value: A): String = description
  }
}

/** Has no instances of its own - a macro would derive them. */
final case class Item(n: Int)

final case class Page[A](items: List[A])
object Page {

  implicit def encoder[A](implicit item: Encoder[A]): Encoder[Page[A]] = new Encoder[Page[A]] {
    def encode(value: Page[A]): String = value.items.map(item.encode).mkString("Page(", ",", ")")
  }

  implicit def decoder[A](implicit item: Decoder[A]): Decoder[Page[A]] = new Decoder[Page[A]] {
    def decode(value: String): Page[A] = Page(value.split(',').toList.map(item.decode))
  }

  implicit def describe[A](implicit item: Describe[A]): Describe[Page[A]] = new Describe[Page[A]] {
    def describe(value: Page[A]): String = value.items.map(item.describe).mkString("Page(", ",", ")")
  }
}

final case class Pair[A, B](first: A, second: B)
object Pair {

  implicit def encoder[A, B](implicit first: Encoder[A], second: Encoder[B]): Encoder[Pair[A, B]] =
    new Encoder[Pair[A, B]] {
      def encode(value: Pair[A, B]): String = s"Pair(${first.encode(value.first)},${second.encode(value.second)})"
    }
}

/** Has no instance at all, also with givens. */
final case class Unrelated(n: Int)
