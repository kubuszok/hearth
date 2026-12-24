package hearth
package examples
package kinds

trait Arity1[A]
trait Arity2[A, B]
trait Arity3[A, B, C]
trait Arity4[A, B, C, D]
trait Arity5[A, B, C, D, E]
trait Arity6[A, B, C, D, E, F]
trait Arity7[A, B, C, D, E, F, G]
trait Arity8[A, B, C, D, E, F, G, H]
trait Arity9[A, B, C, D, E, F, G, H, I]
trait Arity10[A, B, C, D, E, F, G, H, I, J]
trait Arity11[A, B, C, D, E, F, G, H, I, J, K]
trait Arity12[A, B, C, D, E, F, G, H, I, J, K, L]
trait Arity13[A, B, C, D, E, F, G, H, I, J, K, L, M]
trait Arity14[A, B, C, D, E, F, G, H, I, J, K, L, M, N]
trait Arity15[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O]
trait Arity16[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P]
trait Arity17[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q]
trait Arity18[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R]
trait Arity19[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S]
trait Arity20[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T]
trait Arity21[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U]
trait Arity22[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V]

// Only needed for type alias with 22 parameters (fixing 1 parameter).
// We do not support Type.Ctor23.of[...] and above.
trait Arity23[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V, W]

/** Type arguments that differ from each other and from the standard types used next to them in Ctor tests, so a type
  * argument read from the wrong position is caught.
  */
final class Distinct11
final class Distinct12
final class Distinct13
final class Distinct14
final class Distinct15
final class Distinct16
final class Distinct17
final class Distinct18
final class Distinct19
final class Distinct20
final class Distinct21
final class Distinct22

/** The type argument a test fixes with `setX`, different from every argument applied next to it. */
final class Fixed

trait HigherKinded1[F[_]]

/** A higher-kinded algebra with an extra, plain type parameter. */
trait HigherKindedWithExtra[F[_], A]
trait HigherKinded2[F[_, _]]

/** Non-generic supertype of [[MyTC]], so that macro fixtures can splice `instance.name` without referencing the phantom
  * constructor label in generated trees.
  */
trait HasName {
  def name: String
}

/** Tiny type class for testing summoning of instances for type constructors discovered via `Type.decompose1`. */
trait MyTC[F[_]] extends HasName
object MyTC {
  implicit val myTCForList: MyTC[List] = new MyTC[List] {
    def name: String = "MyTC[List]"
  }
  implicit val myTCForOption: MyTC[Option] = new MyTC[Option] {
    def name: String = "MyTC[Option]"
  }
}

/** Mini-Functor-derivation test case: each field is some `G[A]` where `G` is only discovered during expansion. */
final case class Box[A](items: List[A], maybe: Option[A])

/** Resource-like `[F[_], A]` constructor (no cats dependency) for testing decomposition of singleton types. */
trait Res[F[_], A]
trait Eff[A]
trait Db

/** Stable references whose singleton types (`singletons.res.type` etc.) should decompose like their widened types. */
object singletons {
  type StringMap[V] = Map[String, V]

  val res: Res[Eff, Db] = new Res[Eff, Db] {}
  val either: Either[String, Int] = Right(1)
  val opt: Option[Int] = Some(1)
  val list: List[Int] = List(1)
  val str: String = "a"
  val strMap: StringMap[Int] = Map("a" -> 1)
  val hk: HigherKinded1[Option] = new HigherKinded1[Option] {}
  // a singleton of a singleton: `optAlias.type` widens to `opt.type`, which widens to `Option[Int]`
  val optAlias: opt.type = opt
}

/** A class that only EXTENDS a function type (it is not headed by `Function1`). */
class IntPredicate extends (Int => Boolean) {
  def apply(i: Int): Boolean = i > 0
}

object functions {
  type IntToString = Int => String
  val f: Int => String = _.toString
}

// format: off
object Alias {
  type HigherKindedFixedExtra[F[_]] = HigherKindedWithExtra[F, String]
  // A witness constructor, as derivations use to stand for "any F" when applying an algebra.
  type WitnessCtor[A] = Any
  type Renamed1[A] = Arity1[A]
  type Extra1[A] = Unit
  type FixedFront1[A] = Arity2[Unit, A]
  type FixedBack1[A] = Arity2[A, Unit]

  type Swapped2[A, B] = Arity2[B, A]
  type Rotated3[A, B, C] = Arity3[C, A, B]
  type Duplicated1[A] = Arity2[A, A]
  type LiteralFront1[A] = Arity2[1, A]
  type Reversed22[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V] =
    Arity22[V, U, T, S, R, Q, P, O, N, M, L, K, J, I, H, G, F, E, D, C, B, A]

  type Renamed2[A, B] = Arity2[A, B]
  type Extra2[A, B] = Arity1[A]
  type FixedFront2[A, B] = Arity3[Unit, A, B]
  type FixedBack2[A, B] = Arity3[A, B, Unit]

  type Renamed3[A, B, C] = Arity3[A, B, C]
  type Extra3[A, B, C] = Arity2[A, B]
  type FixedFront3[A, B, C] = Arity4[Unit, A, B, C]
  type FixedBack3[A, B, C] = Arity4[A, B, C, Unit]

  type Renamed4[A, B, C, D] = Arity4[A, B, C, D]
  type Extra4[A, B, C, D] = Arity3[A, B, C]
  type FixedFront4[A, B, C, D] = Arity5[Unit, A, B, C, D]
  type FixedBack4[A, B, C, D] = Arity5[A, B, C, D, Unit]

  type Renamed5[A, B, C, D, E] = Arity5[A, B, C, D, E]
  type Extra5[A, B, C, D, E] = Arity4[A, B, C, D]
  type FixedFront5[A, B, C, D, E] = Arity6[Unit, A, B, C, D, E]
  type FixedBack5[A, B, C, D, E] = Arity6[A, B, C, D, E, Unit]

  type Renamed6[A, B, C, D, E, F] = Arity6[A, B, C, D, E, F]
  type Extra6[A, B, C, D, E, F] = Arity5[A, B, C, D, E]
  type FixedFront6[A, B, C, D, E, F] = Arity7[Unit, A, B, C, D, E, F]
  type FixedBack6[A, B, C, D, E, F] = Arity7[A, B, C, D, E, F, Unit]

  type Renamed7[A, B, C, D, E, F, G] = Arity7[A, B, C, D, E, F, G]
  type Extra7[A, B, C, D, E, F, G] = Arity6[A, B, C, D, E, F]
  type FixedFront7[A, B, C, D, E, F, G] = Arity8[Unit, A, B, C, D, E, F, G]
  type FixedBack7[A, B, C, D, E, F, G] = Arity8[A, B, C, D, E, F, G, Unit]

  type Renamed8[A, B, C, D, E, F, G, H] = Arity8[A, B, C, D, E, F, G, H]
  type Extra8[A, B, C, D, E, F, G, H] = Arity7[A, B, C, D, E, F, G]
  type FixedFront8[A, B, C, D, E, F, G, H] = Arity9[Unit, A, B, C, D, E, F, G, H]
  type FixedBack8[A, B, C, D, E, F, G, H] = Arity9[A, B, C, D, E, F, G, H, Unit]

  type Renamed9[A, B, C, D, E, F, G, H, I] = Arity9[A, B, C, D, E, F, G, H, I]
  type Extra9[A, B, C, D, E, F, G, H, I] = Arity8[A, B, C, D, E, F, G, H]
  type FixedFront9[A, B, C, D, E, F, G, H, I] = Arity10[Unit, A, B, C, D, E, F, G, H, I]
  type FixedBack9[A, B, C, D, E, F, G, H, I] = Arity10[A, B, C, D, E, F, G, H, I, Unit]

  type Renamed10[A, B, C, D, E, F, G, H, I, J] = Arity10[A, B, C, D, E, F, G, H, I, J]
  type Extra10[A, B, C, D, E, F, G, H, I, J] = Arity9[A, B, C, D, E, F, G, H, I]
  type FixedFront10[A, B, C, D, E, F, G, H, I, J] = Arity11[Unit, A, B, C, D, E, F, G, H, I, J]
  type FixedBack10[A, B, C, D, E, F, G, H, I, J] = Arity11[A, B, C, D, E, F, G, H, I, J, Unit]

  type Renamed11[A, B, C, D, E, F, G, H, I, J, K] = Arity11[A, B, C, D, E, F, G, H, I, J, K]
  type Extra11[A, B, C, D, E, F, G, H, I, J, K] = Arity10[A, B, C, D, E, F, G, H, I, J]
  type FixedFront11[A, B, C, D, E, F, G, H, I, J, K] = Arity12[Unit, A, B, C, D, E, F, G, H, I, J, K]
  type FixedBack11[A, B, C, D, E, F, G, H, I, J, K] = Arity12[A, B, C, D, E, F, G, H, I, J, K, Unit]

  type Renamed12[A, B, C, D, E, F, G, H, I, J, K, L] = Arity12[A, B, C, D, E, F, G, H, I, J, K, L]
  type Extra12[A, B, C, D, E, F, G, H, I, J, K, L] = Arity11[A, B, C, D, E, F, G, H, I, J, K]
  type FixedFront12[A, B, C, D, E, F, G, H, I, J, K, L] = Arity13[Unit, A, B, C, D, E, F, G, H, I, J, K, L]
  type FixedBack12[A, B, C, D, E, F, G, H, I, J, K, L] = Arity13[A, B, C, D, E, F, G, H, I, J, K, L, Unit]

  type Renamed13[A, B, C, D, E, F, G, H, I, J, K, L, M] = Arity13[A, B, C, D, E, F, G, H, I, J, K, L, M]
  type Extra13[A, B, C, D, E, F, G, H, I, J, K, L, M] = Arity12[A, B, C, D, E, F, G, H, I, J, K, L]
  type FixedFront13[A, B, C, D, E, F, G, H, I, J, K, L, M] = Arity14[Unit, A, B, C, D, E, F, G, H, I, J, K, L, M]
  type FixedBack13[A, B, C, D, E, F, G, H, I, J, K, L, M] = Arity14[A, B, C, D, E, F, G, H, I, J, K, L, M, Unit]

  type Renamed14[A, B, C, D, E, F, G, H, I, J, K, L, M, N] = Arity14[A, B, C, D, E, F, G, H, I, J, K, L, M, N]
  type Extra14[A, B, C, D, E, F, G, H, I, J, K, L, M, N] = Arity13[A, B, C, D, E, F, G, H, I, J, K, L, M]
  type FixedFront14[A, B, C, D, E, F, G, H, I, J, K, L, M, N] = Arity15[Unit, A, B, C, D, E, F, G, H, I, J, K, L, M, N]
  type FixedBack14[A, B, C, D, E, F, G, H, I, J, K, L, M, N] = Arity15[A, B, C, D, E, F, G, H, I, J, K, L, M, N, Unit]

  type Renamed15[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O] = Arity15[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O]
  type Extra15[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O] = Arity14[A, B, C, D, E, F, G, H, I, J, K, L, M, N]
  type FixedFront15[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O] = Arity16[Unit, A, B, C, D, E, F, G, H, I, J, K, L, M, N, O]
  type FixedBack15[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O] = Arity16[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, Unit]

  type Renamed16[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P] = Arity16[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P]
  type Extra16[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P] = Arity15[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O]
  type FixedFront16[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P] = Arity17[Unit, A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P]
  type FixedBack16[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P] = Arity17[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Unit]

  type Renamed17[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q] = Arity17[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q]
  type Extra17[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q] = Arity16[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P]
  type FixedFront17[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q] = Arity18[Unit, A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q]
  type FixedBack17[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q] = Arity18[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, Unit]

  type Renamed18[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R] = Arity18[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R]
  type Extra18[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R] = Arity17[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q]
  type FixedFront18[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R] = Arity19[Unit, A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R]
  type FixedBack18[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R] = Arity19[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, Unit]

  type Renamed19[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S] = Arity19[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S]
  type Extra19[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S] = Arity18[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R]
  type FixedFront19[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S] = Arity20[Unit, A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S]
  type FixedBack19[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S] = Arity20[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, Unit]

  type Renamed20[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T] = Arity20[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T]
  type Extra20[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T] = Arity19[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S]
  type FixedFront20[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T] = Arity21[Unit, A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T]
  type FixedBack20[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T] = Arity21[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, Unit]

  type Renamed21[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U] = Arity21[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U]
  type Extra21[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U] = Arity20[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T]
  type FixedFront21[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U] = Arity22[Unit, A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U]
  type FixedBack21[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U] = Arity22[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, Unit]

  type Renamed22[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V] = Arity22[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V]
  type Extra22[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V] = Arity21[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U]
  type FixedFront22[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V] = Arity23[Unit, A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V]
  type FixedBack22[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V] = Arity23[A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V, Unit]
}
// format: on
