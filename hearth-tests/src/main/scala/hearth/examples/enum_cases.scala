package hearth
package examples

object enumcases {

  /** Decides how fixtures split a type into cases. */
  trait Instance[A] { def describe(value: A): String }
  object Instance {
    def of[A](name: String): Instance[A] = (value: A) => s"$name($value)"
  }

  trait Named { def name: String }

  sealed trait Animal
  object Animal {
    case class Dog(name: String) extends Animal with Named
    case class Cat(name: String, lives: Int) extends Animal with Named
    case object Ghost extends Animal
    case object shadow extends Animal
  }
  sealed trait Bird extends Animal
  object Bird {
    sealed trait Flightless extends Bird
    case class Penguin(height: Int) extends Flightless
    case object Kiwi extends Flightless
    case class Parrot(words: Int) extends Bird
    implicit val instance: Instance[Bird] = Instance.of("bird")
  }

  sealed trait Diamond
  object Diamond {
    sealed trait Left extends Diamond
    sealed trait Right extends Diamond
    case class OnlyLeft(value: Int) extends Left
    case class Both(value: Int) extends Left with Right
    case class OnlyRight(value: Int) extends Right
  }

  sealed trait WithConcrete
  object WithConcrete {
    sealed class Parent(val value: Int) extends WithConcrete { override def toString(): String = s"Parent($value)" }
    case class Child(v: Int) extends Parent(v) { override def toString(): String = s"Child($v)" }
    case class Other(value: Int) extends WithConcrete
  }

  sealed trait SameNames
  object SameNames {
    object Outer { case class Green(value: Int) extends SameNames }
    case class Green(text: String) extends SameNames
  }

  sealed trait WithOpenLeaf
  object WithOpenLeaf {
    sealed trait Nested extends WithOpenLeaf
    abstract class Open extends Nested
    case class Closed(value: Int) extends Nested
  }
  final class OpenLeafImpl extends WithOpenLeaf.Open { override def toString(): String = "OpenLeafImpl" }

  sealed trait WithSealedCaseClass
  object WithSealedCaseClass {
    sealed case class Base(value: Int) extends WithSealedCaseClass
    final class Extended(text: String) extends Base(1) { override def toString(): String = s"Extended($text)" }
    case class Other(value: Int) extends WithSealedCaseClass
  }

  sealed trait TwoConcrete
  object TwoConcrete {
    sealed class Parent1 extends TwoConcrete
    case class Child1() extends Parent1
    sealed class Parent2 extends TwoConcrete
    case class Child2() extends Parent2
  }

  sealed trait Acronyms
  object Acronyms {
    case class JSON(value: Int) extends Acronyms
    case class XMLNode(value: Int) extends Acronyms
  }

  sealed trait Gadt[A]
  object Gadt {
    case class IntLit(value: Int) extends Gadt[Int]
    case class StringLit(value: String) extends Gadt[String]
    case class Wrapped[A](value: A) extends Gadt[A]
  }

  sealed trait Covariant[+A]
  object Covariant {
    sealed trait NonEmpty[+A] extends Covariant[A]
    case class One[+A](value: A) extends NonEmpty[A]
    case class Two[+A](first: A, second: A) extends NonEmpty[A]
    case object Empty extends Covariant[Nothing]
  }
}
