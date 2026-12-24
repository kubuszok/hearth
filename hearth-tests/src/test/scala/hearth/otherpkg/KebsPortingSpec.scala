package hearth
package otherpkg

/** Call sites for the kebs-3 porting issues. They live in a package different from the macros' own packages, like the
  * original reproductions (`repro.other` calling macros in `repro.macros`).
  */
final class KebsPortingSpec extends MacroSuite {

  final case class IntEntry(value: Int) extends crossquotes.Entry[Int]
  object LabelledIntEntry extends crossquotes.Entry[Int] with crossquotes.LabelledEntry[Int] {
    def value: Int = 1
    def label: String = "labelled"
  }

  group("Type.directChildren of a sealed type declared in a trait") {

    test("children are typed with the prefix of the type asked about, so singletons upcast to it") {
      typed.KebsPortingFixtures
        .testCasesOf[examples.SealedCakeAll.Color]
        .map(_.toString)
        .sorted
        .mkString(",") <==> "Green,Red"
    }

    test("children print with the prefix of the type asked about") {
      val printed = typed.KebsPortingFixtures.testChildTypesOf[examples.SealedCakeAll.Color]
      assert(printed.contains("SealedCakeAll.Red"), s"unexpected children: $printed")
      assert(printed.contains("SealedCakeAll.Green"), s"unexpected children: $printed")
    }
  }

  group("Type.directChildren of an Enumeration value type through aliases") {

    test("Planet.Value") {
      typed.KebsPortingFixtures.testChildrenNamesOf[examples.Planet.Value] <==> "List(Mercury, Venus)"
    }

    test("Planet.Planet (alias of Value)") {
      typed.KebsPortingFixtures.testChildrenNamesOf[examples.Planet.Planet] <==> "List(Mercury, Venus)"
    }

    test("PlanetAliases.P2 (alias of an alias of Value)") {
      typed.KebsPortingFixtures.testChildrenNamesOf[examples.PlanetAliases.P2] <==> "List(Mercury, Venus)"
    }
  }

  group("Scala 2 cross-quotes: types and bounds from the macro's own scope") {

    test("a type from the macro's own package is qualified in the expansion") {
      crossquotes.KebsCrossQuotesFixtures.testSamePackageTypeInQuote.value.toString <==> "42"
    }

    test("bounds of the macro's type parameters are kept inside Expr.quote") {
      crossquotes.KebsCrossQuotesFixtures
        .testBoundedTypeParamsInQuote[Int, IntEntry]
        .entries
        .isEmpty
        .toString <==> "true"
    }

    test("an intersection bound of the macro's type parameter is kept inside Expr.quote") {
      crossquotes.KebsCrossQuotesFixtures
        .testIntersectionBoundedTypeParamsInQuote[Int, LabelledIntEntry.type](LabelledIntEntry)
        .labels
        .mkString <==> "labelled"
    }
  }
}
