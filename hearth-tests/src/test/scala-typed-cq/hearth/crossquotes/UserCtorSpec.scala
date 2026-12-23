package hearth
package crossquotes

import hearth.data.Data

/** Type constructors of kinds that Hearth does not ship, defined by users with `Type.Ctor`, `Type.Ctor.applyArguments`,
  * `Type.Ctor.unapplyArguments` and `Type.Ctor.Of`, following the edge-case matrix of user-defined type constructors.
  */
final class UserCtorSpec extends MacroSuite {

  private val Alg = "hearth.examples.userctors.Alg"
  private val List = "scala.collection.immutable.List"

  group("User-defined type constructors") {

    test("of every kind: apply, unapply (also of a subtype), of, fromUntyped") {
      UserCtorFixtures.testUserCtorsOfEveryKind <==> Data.map(
        "F[_[_], _]" -> Data.map(
          "apply" -> Data(s"$Alg[scala.Option, scala.Int]"),
          "unapply" -> Data.map("F" -> Data(s"$List[scala.Int]"), "A" -> Data("java.lang.String")),
          "unapply of a subtype" -> Data.map("F" -> Data("scala.Option[scala.Int]"), "A" -> Data("scala.Int")),
          "unapply of another type" -> Data(false),
          "fromUntyped" -> Data(s"$Alg[$List, java.lang.String]")
        ),
        "F[_, _[_]]" -> Data.map(
          "apply" -> Data("hearth.examples.userctors.Res[scala.Int, scala.Option]"),
          "unapply" -> Data.map("A" -> Data("java.lang.String"), "F" -> Data(s"$List[scala.Int]"))
        ),
        "F[_[_], _[_]]" -> Data.map(
          "apply" -> Data(s"hearth.examples.userctors.BiAlg[scala.Option, $List]"),
          "unapply" -> Data.map("F" -> Data(s"$List[scala.Int]"), "G" -> Data("scala.Option[scala.Int]"))
        ),
        "F[_[_, _]]" -> Data.map(
          "apply" -> Data("hearth.examples.userctors.OverBinary[hearth.examples.kinds.Arity2]"),
          "unapply" -> Data("scala.util.Either[scala.Int, java.lang.String]")
        ),
        "F[_[_[_]]]" -> Data.map(
          "apply" -> Data("hearth.examples.userctors.OverK1[hearth.examples.kinds.HigherKinded1]"),
          "unapply" -> Data("hearth.examples.kinds.HigherKinded1[scala.Option]")
        )
      )
    }

    test("of aliases reordering or ignoring their parameters, and of variant parameters") {
      UserCtorFixtures.testUserCtorsOfAliasesAndVariance <==> Data.map(
        "alias reordering its parameters: apply" -> Data(s"$Alg[scala.Option, scala.Int]"),
        "alias reordering its parameters: unapply" -> Data.map(
          "A" -> Data("java.lang.String"),
          "F" -> Data(s"$List[scala.Int]")
        ),
        "alias ignoring a parameter: unapply" -> Data(false),
        "variance: unapply" -> Data.map("F" -> Data("scala.Option"), "A" -> Data("java.lang.String"))
      )
    }

    test("composed: a constructor read by one of them is an argument of another") {
      UserCtorFixtures.testUserCtorsComposed <==> Data(s"hearth.examples.userctors.BiAlg[$List, scala.Option]")
    }

    test("misused: a wrong number or kind of arguments fails the expansion with an explanation") {
      UserCtorFixtures.testUserCtorsMisused <==> Data.map(
        "wrong number of arguments" -> Data(
          s"Type.Ctor.applyArguments: $Alg takes 2 type argument(s), but 1 were given"
        ),
        "argument of a wrong kind" -> Data(
          s"Type.Ctor.applyArguments: the type argument 1 of $Alg (scala.Int) should take 1 type parameter(s), but it takes 0"
        )
      )
    }

    test("as implicit evidences in Type.of, Expr.quote, nested quotes, lambdas, anonymous classes and of[G]") {
      UserCtorFixtures.testUserCtorsInQuotes <==> Data.map(
        "Type.of" -> Data(
          s"scala.util.Either[$Alg[scala.Option, scala.Int], hearth.examples.userctors.BiAlg[scala.Some, scala.Option]]"
        ),
        "of a type parameter" -> Data(s"$Alg[$List, scala.Int]"),
        "Expr.quote" -> Data(true),
        "lambda" -> Data(true),
        "anonymous class" -> Data("anonymous class"),
        "nested" -> Data("hearth.examples.userctors.BiAlg[scala.Option, scala.Some] true")
      )
    }
  }
}
