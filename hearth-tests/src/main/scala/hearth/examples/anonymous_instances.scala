package hearth
package examples
package anonymous_instances

trait SimpleTrait {
  def value: Int
}

trait TraitWithConcreteMethod {
  def abstractMethod: String
  def concreteMethod: Int = 42
}

trait TraitWithFinalMethod {
  final def finalMethod: Int = 42
  def abstractMethod: String
}

trait TraitWithTypeParam[A] {
  def value: A
}

abstract class AbstractClassNoArgs {
  def abstractMethod: Int
  def concreteMethod: String = "concrete"
}

abstract class AbstractClassWithArgs(val x: Int, val y: String) {
  def abstractMethod: Int
}

// Used through (chained, renaming, reordering) aliases, whose type parameters don't line up with the class's ones.
abstract class GenericAbstractClassWithArgs[R, A](val x: Int, val y: String) {
  def abstractMethod: Int
}
object GenericAbstractClassWithArgs {
  type Partial[A] = GenericAbstractClassWithArgs[Any, A]
  type Reordered[B, C] = GenericAbstractClassWithArgs[C, B]
  type ReorderedPartial[D] = Reordered[D, Any]
}

abstract class AbstractClassMultipleCtors(val x: Int) {
  @scala.annotation.nowarn
  def this(x: Int, y: String) = this(x)
  def abstractMethod: String
}

final class FinalClass {
  def method: Int = 42
}

sealed trait SealedTrait {
  def method: Int
}

trait DiamondBase {
  def method: Int
}

trait DiamondLeft extends DiamondBase {
  override def method: Int = 1
}

trait DiamondRight extends DiamondBase {
  override def method: Int = 2
}

trait MixinA {
  def fromA: String
}

trait MixinB {
  def fromB: Int
}

abstract class ClassWithMixins extends MixinA {
  def abstractMethod: Int
}

trait TraitWithOverloads {
  def overloaded(a: Int): String
  def overloaded(a: String): Int
  def overloaded(a: Int, b: Int): Int
}

trait TraitWithGenericMethod {
  def identity[T](t: T): T
}

trait TraitWithBoundedGenericMethod {
  def firstOf[T <: AnyRef](xs: List[T]): T
}

/** Generic method whose declared return is CONCRETE (`String`), independent of the method's type parameter. The
  * override body must see `OverrideContext.returnType = String` (not `Any`).
  */
trait TraitWithGenericConcreteReturn {
  def describe[T](x: T): String
}

/** Generic method with NO value parameter list, so the override body cannot recover the type parameter from any
  * argument — it must use `OverrideContext.typeParameters` to name `T` and `returnType` (`List[T]`) to build a result.
  */
trait TraitWithGenericFactory {
  def emptyList[T]: List[T]
}

/** Symbolic / operator method name — the override member must be emitted under the operator name `+`. */
trait TraitWithSymbolicMethod {
  def +(x: Int): Int
}

/** Method with a trailing implicit parameter clause — the override must keep the `implicit` modifier on the second
  * clause, otherwise it stays abstract (signature mismatch) and the instance cannot be constructed.
  */
trait TraitWithImplicitParam {
  def run(cmd: String)(implicit cfg: Int): String
}

/** Abstract `val` member — overriding it with a `def` is rejected ("stable, immutable value required"), so the override
  * must be emitted as a `val`.
  */
trait TraitWithAbstractVal {
  val abstractVal: String
}

/** `this.type` return — the override's declared result must be the synthesized subtype's `this.type`, otherwise
  * returning `this` does not conform (the member type's `this.type` points at the parent trait). `sibling` is an
  * ordinary method (`returnsThisType = false`), so an override body must tell the two apart via
  * `OverrideContext.returnsThisType` — returning `self` for `chain` but a real value for `sibling`. A wrong flag in
  * either direction is a compile error (self is not an `Int`; `7` is not a `this.type`).
  */
trait TraitWithThisTypeReturn {
  def chain: this.type
  def sibling: Int
}

@scala.annotation.nowarn
trait TraitWithVisibility {
  def publicMethod: Int
  protected def protectedMethod: Int
  private[anonymous_instances] def packagePrivateMethod: Int = 0
}

trait TraitWithValAndVar {
  val abstractVal: Int
  var abstractVar: String
  def abstractDef: Boolean
}

trait GenericParent[A] {
  def value: A
  def transform(a: A): A
}

abstract class PrivateConstructor private (val x: Int) {
  def abstractMethod: String
}

abstract class PackagePrivateConstructor private[anonymous_instances] (val x: Int) {
  def abstractMethod: String
}

abstract class AbstractClassWithDefaults(val x: Int, val y: String = "default") {
  def abstractMethod: Int
}

trait TraitWithVarargMethod {
  def sum(xs: Int*): Int
}

/** Only visible inside `hearth.examples.anonymous_instances` — test fixtures resolve it via `UntypedType.fromClassName`
  * to exercise the `TypeInaccessible` error (the call site cannot even name it).
  */
private[anonymous_instances] trait PackagePrivateTrait {
  def value: Int
}

/** A trait whose abstract method mentions an inner type of the trait: the override's type is `this.Embedded` of the new
  * instance, not a projection.
  */
trait TraitWithEmbedded {
  trait Embedded { def m(x: Int, y: Double): String }
  def referencesEmbedded(): Embedded
  def takesEmbedded(embedded: Embedded): Int
}

/** A higher-kinded algebra with an extra type parameter, used through an alias fixing it and applied to a witness. */
trait AlgebraWithExtra[F[_], T] {
  def a(i: Int): F[T]
}
object AlgebraWithExtra {
  type FixedString[F[_]] = AlgebraWithExtra[F, String]
  type Witness[A] = Any
}

/** A type class with a type member, which the methods of [[AlgebraWithDependentTypes]] depend on. */
trait DepFn[A] {
  type Out
  def apply(a: A): Out
}
object DepFn {
  val intToString: DepFn[Int] { type Out = String } = new DepFn[Int] {
    type Out = String
    def apply(a: Int): String = s"int:$a"
  }

  /** The same instance, with its `Out` unknown to the static type. */
  val abstractOut: DepFn[Int] = intToString
}

/** An algebra whose methods have dependent types: a later parameter or the result mentions an earlier parameter. */
trait AlgebraWithDependentTypes {
  def dependent[A](f: DepFn[A])(out: f.Out): List[A => f.Out]
  def dependentResult[A](f: DepFn[A])(a: A): f.Out
}
object AlgebraWithDependentTypes {
  val impl: AlgebraWithDependentTypes = new AlgebraWithDependentTypes {
    def dependent[A](f: DepFn[A])(out: f.Out): List[A => f.Out] = List((_: A) => out, (a: A) => f(a))
    def dependentResult[A](f: DepFn[A])(a: A): f.Out = f(a)
  }
}

/** A higher-kinded algebra with an abstract type member, fixed by a refinement in `Aux`. */
trait AlgWithTypeMember[F[_]] {
  type T
  def a(i: Int): F[T]
}
object AlgWithTypeMember {
  type Aux[F[_], T0] = AlgWithTypeMember[F] { type T = T0 }

  def ofList[T0](values: T0*): Aux[List, T0] = new AlgWithTypeMember[List] {
    type T = T0
    def a(i: Int): List[T0] = values.toList.take(i)
  }
}

/** An algebra whose abstract type member has an upper bound. */
trait AlgWithTypeBound[F[_]] {
  type T <: AlgWithTypeBound.Shape
  def t: F[T]
}
object AlgWithTypeBound {
  sealed abstract class Shape
  case object Circle extends Shape
  case object Square extends Shape
  type Aux[F[_], T0 <: Shape] = AlgWithTypeBound[F] { type T = T0 }
}

/** An algebra whose abstract type member is a type constructor, used as a context bound. */
trait AlgWithAbstractTypeClass[F[_]] {
  type TC[T]
  def a[T: TC](t: T): F[String]
}
object AlgWithAbstractTypeClass {
  type Aux[F[_], TC0[_]] = AlgWithAbstractTypeClass[F] { type TC[T] = TC0[T] }

  val ofOrdering: Aux[List, Ordering] = new AlgWithAbstractTypeClass[List] {
    type TC[T] = Ordering[T]
    def a[T: TC](t: T): List[String] = List(t.toString)
  }
}

/** A type constructor that is an alias, not a class (an erased witness, as in tagless-final derivations). */
object ErasedWitness {
  type W[A] = Any

  val typeMemberAlg: AlgWithTypeMember[W] = new AlgWithTypeMember[W] {
    type T = String
    def a(i: Int): W[String] = "a" * i
  }
}

/** A context bound on an abstract type-constructor member next to one on a class. */
trait AlgWithTypeClassMemberAndOrdering[F[_]] {
  type TC[T]
  def a[T: TC](t: T): F[String]
  def b[T: Ordering](t: T): F[String]
}
object AlgWithTypeClassMemberAndOrdering {
  val ofOrdering: AlgWithTypeClassMemberAndOrdering[Option] = new AlgWithTypeClassMemberAndOrdering[Option] {
    type TC[T] = Ordering[T]
    def a[T: TC](t: T): Option[String] = Some(s"a:$t")
    def b[T: Ordering](t: T): Option[String] = Some(s"b:$t")
  }
}
