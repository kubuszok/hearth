package hearth
package sandwich

import hearth.crossquotes.{GeneratedCtorFixtures, UserCtorFixtures}
import hearth.data.Data
import hearth.sandwich.examples213.Examples213
import hearth.sandwich.examples3.Examples3

/** User-defined type constructors (hand-written and generated) applied to types compiled by the other Scala version. */
final class UserCtorsSandwichSpec extends MacroSuite {

  private def expected(pkg: String, owner: String): Data = Data.map(
    "unapply" -> Data.map("F" -> Data("scala.Some[scala.Int]"), "A" -> Data("scala.Long")),
    "unapply of a subtype" -> Data.map("F" -> Data("scala.Option[scala.Int]"), "A" -> Data("scala.Int")),
    "apply" -> Data(s"hearth.sandwich.$pkg.$owner.SandwichAlg[scala.collection.immutable.List, java.lang.String]")
  )

  group("User-defined type constructors - sandwich") {

    test("Scala 3 macros apply them to Scala 2 types".ignoreOnScala2_13) {
      UserCtorFixtures.testUserCtorOnType[
        Examples213.SandwichAlg[Some, Long],
        Examples213.SandwichAlgOfOptionInt
      ] <==> expected("examples213", "Examples213")
      GeneratedCtorFixtures.testUserCtorOnType[
        Examples213.SandwichAlg[Some, Long],
        Examples213.SandwichAlgOfOptionInt
      ] <==> expected("examples213", "Examples213")
    }

    test("Scala 2 macros apply them to Scala 3 types".ignoreOnScala3) {
      UserCtorFixtures.testUserCtorOnType[
        Examples3.SandwichAlg[Some, Long],
        Examples3.SandwichAlgOfOptionInt
      ] <==> expected("examples3", "Examples3")
      GeneratedCtorFixtures.testUserCtorOnType[
        Examples3.SandwichAlg[Some, Long],
        Examples3.SandwichAlgOfOptionInt
      ] <==> expected("examples3", "Examples3")
    }
  }
}
