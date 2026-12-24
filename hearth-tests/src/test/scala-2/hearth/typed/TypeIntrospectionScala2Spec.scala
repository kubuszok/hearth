package hearth
package typed

import hearth.data.Data
import hearth.examples.typeintrospection.*

/** Macro implementation is in [[TypesFixturesImpl]] */
final class TypeIntrospectionScala2Spec extends MacroSuite {

  group("trait typed.Types") {

    group("methods: Type.{unionMembers, unionOf}, expected behavior on Scala 2") {
      import TypesFixtures.testUnionOf

      test("there are no union types, so no union is built") {
        testUnionOf[Left, Right, Any] <==> Data.map(
          "Type.unionOf(A, B) =:= A | B" -> Data("<none>"),
          "Type.unionOf(A) =:= A" -> Data("<none>")
        )
      }
    }
  }
}
