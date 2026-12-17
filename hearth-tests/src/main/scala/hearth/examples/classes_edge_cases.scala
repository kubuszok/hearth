package hearth
package examples
package classesedge

// --- Class ---

class ClassWithOverloads {
  def foo(i: Int): Int = i
  def foo(s: String): String = s
  def bar: Int = 1
}

// --- CaseClass ---

case class CCEmpty()

// Declared in an order that differs from the alphabetical one.
case class CCDeclarationOrder(zeta: Int, alpha: String, mid: Boolean)

case class CCGeneric2[A, B](a: A, b: B)
object CCGeneric2 {
  type Flipped[B, A] = CCGeneric2[A, B]
  type IntFirst[B] = CCGeneric2[Int, B]
}

object CCAliases {
  type Plain = CCDeclarationOrder
}

case class CCMultipleParamLists(i: Int)(val s: String) {
  override def toString(): String = s"CCMultipleParamLists($i)($s)"
}

case class CCImplicitParam(i: Int)(implicit val s: String) {
  override def toString(): String = s"CCImplicitParam($i)($s)"
}

case class CCWithAuxiliaryCtor(i: Int, s: String) {
  def this(i: Int) = this(i, "aux")
}

case class CCPrivateCtor private (i: Int)

case class CCHearthPrivateCtor private[hearth] (i: Int)

case class CCValueClass(value: Int) extends AnyVal

object CCOuter {
  case class CCNested(i: Int)
}

class CCContainer {
  case class CCInner(i: Int, s: String)
}
object CCContainerInstance extends CCContainer

// --- Enum ---

sealed abstract class SealedAbstractShape
object SealedAbstractShape {
  final case class Circle(r: Int) extends SealedAbstractShape
  case object Dot extends SealedAbstractShape
}

sealed trait Animal
object Animal {
  sealed trait Mammal extends Animal
  final case class Dog(name: String) extends Mammal
  case object Cat extends Mammal
  final case class Fish(name: String) extends Animal
}

/** Children declared in non-alphabetical order; the tests read this hierarchy from class files. */
sealed trait ShapeFromClassFiles
object ShapeFromClassFiles {
  final case class Circle(radius: Double) extends ShapeFromClassFiles
  final case class Rectangle(width: Double, height: Double) extends ShapeFromClassFiles
  case object NoShape extends ShapeFromClassFiles
}

sealed trait SealedWithoutChildren

// --- SingletonValue ---

object PlainObject {
  override def toString(): String = "PlainObject"
}

// --- JavaBean ---

class ScalaBean {
  private var name: String = ""
  private var count: Int = 0
  private var active: Boolean = false

  def getName(): String = name
  def setName(name: String): Unit = this.name = name
  def getCount(): Int = count
  def setCount(count: Int): Unit = this.count = count
  def isActive(): Boolean = active
  def setActive(active: Boolean): Unit = this.active = active

  override def toString(): String = s"ScalaBean($name, $count, $active)"
}

class ScalaBeanHearthPrivateCtor private[hearth] () {
  override def toString(): String = "ScalaBeanHearthPrivateCtor"
}

// --- AnonymousInstance ---

trait AITraitWithProtected {
  def publicMethod: Int
  protected def protectedMethod: Int
  def callProtected: Int = protectedMethod
}

trait AITraitWithByName {
  def lazily(x: => Int): Int
}

trait AITraitWithVar {
  var abstractVar: String
}

// Case classes with default values declared in a trait, used through an object extending it: the default values live
// in the companion, which is reached through the object (`CaseClassesInTrait.UserInTrait`), not through the trait.
trait CaseClassesInTrait {
  case class UserInTrait(name: String, age: Int = 42)
  case class BoxInTrait[A](value: A, label: String = "box")
}
object CaseClassesInTrait extends CaseClassesInTrait

// A method overloading the name of a case field must not be taken for the field's accessor.
final case class CaseFieldOverloadedByMethod(paths: Int = 0) {
  def paths(newPaths: Int): CaseFieldOverloadedByMethod = copy(paths = newPaths)
}

// Back-quoted names: Scala 2 encodes the operators (`US$divAlaska`) and marks a field with a trailing space.
final case class SpacedFieldNames(` x `: Int, `kebab-case`: String)
sealed trait SymbolicNames
object SymbolicNames {
  case object `US/Alaska` extends SymbolicNames
  final case class `a+b`(value: Int) extends SymbolicNames
}

// Subtypes whose type parameters are not (directly) the type arguments of the parent.
sealed trait Indexed[A]
object Indexed {
  final case class Same[A](value: A) extends Indexed[A]
  final case class InList[X](values: List[X]) extends Indexed[List[X]]
  final case class Unrelated[X](value: X) extends Indexed[List[Int]]
}

sealed trait IndexedByConstructor[A]
object IndexedByConstructor {
  final case class Wrapped[F[_], X](value: F[X]) extends IndexedByConstructor[F[X]]
}

sealed trait IndexedByMap[A]
object IndexedByMap {
  final case class InMap[V, K](values: Map[K, V]) extends IndexedByMap[List[Map[K, V]]]
}

final case class InvariantBox[A](value: A)
sealed trait WithUndetermined[A]
object WithUndetermined {
  final case class Boxed[X](
      box: InvariantBox[X],
      value: X,
      values: List[X],
      bounded: InvariantBox[? <: X],
      both: InvariantBox[X & Serializable]
  ) extends WithUndetermined[Int]
}

sealed trait PartlyDetermined[A]
object PartlyDetermined {
  final case class Pair[X, A](unknown: InvariantBox[? <: X], known: InvariantBox[A]) extends PartlyDetermined[A]
}

sealed trait NestedUndetermined[A]
object NestedUndetermined {
  final case class Direct[A](value: A) extends NestedUndetermined[A]
  sealed trait Nested[X] extends NestedUndetermined[Int]
  final case class Leaf[X](box: InvariantBox[X], value: X) extends Nested[X]
}

sealed trait HigherKindedParent[F[_]]
object HigherKindedParent {
  final case class A1[F[_]](value: F[Int]) extends HigherKindedParent[F]
  final case class A2[G[_]](values: List[G[String]]) extends HigherKindedParent[G]
}
