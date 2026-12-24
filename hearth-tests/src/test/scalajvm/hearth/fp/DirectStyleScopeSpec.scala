package hearth
package fp

import hearth.fp.DirectStyle.{runSafe, scope}
import hearth.fp.effect.*

final class DirectStyleScopeSpec extends Suite {

  type E[A] = Either[String, A]
  type OptionRunSafe = DirectStyle.RunSafe[Option]

  final case class Point(x: Int, y: Int)

  group("DirectStyle.scope") {

    test("extracts values and short-circuits on the first failure") {
      scope[Option](runSafe(Option(1)) + runSafe(Option(2))) ==> Some(3)
      scope[Option](runSafe(Option(1)) + runSafe(Option.empty[Int])) ==> None
      scope[E](runSafe(Right(1): E[Int]) + runSafe(Left("error"): E[Int])) ==> Left("error")
    }

    test("extracts values whose type is a subtype of F (Some, Right, Left)") {
      scope[Option](runSafe(Some(1)) + runSafe(Option(2))) ==> Some(3)
      scope[Option](runSafe(Some(1)) + runSafe(None: Option[Int])) ==> None
      scope[E](runSafe(Right(1)) + runSafe(Right(2))) ==> Right(3)
      scope[E](runSafe(Right(1)) + runSafe(Left("error"): Left[String, Int])) ==> Left("error")
      scope[Option](scope[E](runSafe(Some(1)) + runSafe(Right(2)))) ==> Some(Right(3))
    }

    test("does not evaluate the rest of the block after a failure") {
      var evaluated = false
      scope[Option] {
        hearth.fp.ignore(runSafe(Option.empty[Int]))
        evaluated = true
      } ==> None
      evaluated ==> false
    }

    test("a failure in a nested scope of the same F fails only that scope") {
      scope[Option] {
        val a = runSafe(Option(10))
        val inner: Option[Int] = scope[Option](runSafe(Option(a)) + runSafe(Option.empty[Int]))
        (a, inner)
      } ==> Some((10, None))
    }

    test("runSafe belongs to the innermost scope of its F, through scopes of other Fs") {
      scope[Option] {
        scope[E] {
          val fromOption = runSafe(Option(5))
          val fromEither = runSafe(if (fromOption > 3) Left("too big"): E[Int] else Right(fromOption))
          fromOption + fromEither
        }
      } ==> Some(Left("too big"))
      scope[Option](scope[E](runSafe(Option.empty[Int]))) ==> None
    }

    test("three nested levels of the same F") {
      scope[Option] {
        val a = runSafe(Option(1))
        val b = scope[Option] {
          val c = scope[Option](runSafe(Option.empty[Int]))
          runSafe(Option(2)) + c.getOrElse(100)
        }
        a + runSafe(b)
      } ==> Some(103)
    }

    test("works in closures, by-name arguments, pattern matches, local definitions and classes") {
      scope[Option](List(1, 2, 3).map(i => runSafe(Option(i * 2)))) ==> Some(List(2, 4, 6))
      scope[Option](Option.empty[Int].getOrElse(runSafe(Option(7)))) ==> Some(7)
      scope[Option] {
        Point(runSafe(Option(1)), 2) match {
          case Point(x, y) => x + y + runSafe(Option(3))
        }
      } ==> Some(6)
      scope[Option] {
        List(Option(1), Option(2)).collect { case Some(v) if v > 1 => runSafe(Option(v * 10)) }
      } ==> Some(List(20))
      scope[Option] {
        def twice(o: Option[Int]): Int = runSafe(o) * 2
        twice(Option(4)) + twice(Option(5))
      } ==> Some(18)
      scope[Option] {
        class Adder(base: Int) { def add(o: Option[Int]): Int = base + runSafe(o) }
        new Adder(1).add(Option(2))
      } ==> Some(3)
    }

    test("helper methods take the RunSafe implicitly, also from nested scopes and closures") {
      def sum(a: Option[Int], b: Option[Int])(implicit rs: DirectStyle.RunSafe[Option]): Int =
        runSafe(a) + runSafe(b)
      def total[F[_]](values: List[F[Int]])(implicit rs: DirectStyle.RunSafe[F]): Int =
        values.map(runSafe(_)).sum

      scope[Option](sum(Option(1), Option(2))) ==> Some(3)
      scope[Option](sum(Option(1), None)) ==> None
      scope[Option](List(1, 2).map(i => sum(Option(i), Option(i))).sum) ==> Some(6)
      scope[Option](total(List(Option(1), Option(2)))) ==> Some(3)
      scope[E](total[E](List(Right(1), Left("error")))) ==> Left("error")
      scope[Option] {
        scope[E](sum(Option(1), Option(2)) + total[E](List(Right(3)))).getOrElse(0)
      } ==> Some(6)
    }

    test("helper methods take the RunSafe through a type alias or by name") {
      def viaAlias(o: Option[Int])(implicit rs: OptionRunSafe): Int = runSafe(o)
      def byName(o: Option[Int])(implicit rs: => DirectStyle.RunSafe[Option]): Int = rs(o)

      scope[Option](viaAlias(Option(1)) + byName(Option(2))) ==> Some(3)
      scope[Option](viaAlias(None)) ==> None
      scope[Option](byName(None)) ==> None
    }

    test("mixes with DirectStyle.scoped in both directions") {
      DirectStyle[Option].scoped { outer =>
        outer(Option(1)) + scope[Option](runSafe(Option(2))).getOrElse(0)
      } ==> Some(3)
      scope[Option] {
        DirectStyle[Option].scoped(inner => inner(Option(1)) + runSafe(Option(2))).getOrElse(0)
      } ==> Some(3)
    }

    test("MIO.Scope is the implicit parameter of MIO helpers") {
      def sum(a: MIO[Int], b: MIO[Int])(implicit rs: MIO.Scope): Int = runSafe(a) + runSafe(b)
      MIO.scope(sum(MIO.pure(1), MIO.pure(2))).unsafe.runSync._2 ==> Right(3)
    }

    test("the same helper works inside scoped with an implicit RunSafe") {
      def sum(a: Option[Int], b: Option[Int])(implicit rs: DirectStyle.RunSafe[Option]): Int =
        runSafe(a) + runSafe(b)
      DirectStyle[Option].scoped(implicit rs => sum(Option(1), Option(2))) ==> Some(3)
      DirectStyle[Option].scoped(implicit rs => sum(Option(1), None)) ==> None
      MIO.scoped(implicit rs => runSafe(MIO.pure(1)) + runSafe(MIO.pure(2))).unsafe.runSync._2 ==> Right(3)
    }

    test("MIO.scope keeps logs and errors") {
      val (state, result) = MIO
        .scope {
          runSafe(Log.info("first"))
          runSafe(MIO.pure(1)) + runSafe(MIO.pure(2))
        }
        .unsafe
        .runSync
      result ==> Right(3)
      assert(state.logs.render.fromInfo("root").contains("first"))

      val (_, failed) = MIO
        .scope {
          runSafe(MIO.fail[Int](new Exception("boom"))) + 1
        }
        .unsafe
        .runSync
      assert(failed.isLeft)
    }
  }
}
