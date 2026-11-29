package hearth
package typed

import hearth.data.Data

/** Macro implementation is in [[TypesFixturesImpl]] */
final class TypePrintingScala2Spec extends MacroSuite {

  // Scala 3 prints types with its compiler's printer, which shows a projection as `DepFn[scala.Int].Out`.
  group("Type.plainPrint on Scala 2") {

    test("keeps the prefix of a projection of an abstract type member") {
      TypesFixtures.testNamesPrinters[examples.anonymous_instances.DepFn[Int]#Out] <==> Data.map(
        "Type.shortName" -> Data("Out"),
        "Type.fqcn" -> Data("hearth.examples.anonymous_instances.DepFn"),
        "Type.plainPrint" -> Data("hearth.examples.anonymous_instances.DepFn[scala.Int]#Out"),
        "Type.prettyPrint" -> Data("hearth.examples.anonymous_instances.DepFn[scala.Int]#Out")
      )
    }
  }
}
