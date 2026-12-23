package hearth
package otherpkg

final class KebsPortingScala3Spec extends MacroSuite {

  group("Type.directChildren of a Scala 3 enum declared in a trait") {

    test("children are typed with the prefix of the type asked about, so singletons upcast to it") {
      typed.KebsPortingFixtures.testCasesOf[examples.EnumCakeAll.Level].map(_.toString).sorted.mkString(",") <==> "A,B"
    }

    test("children print with the prefix of the type asked about") {
      val printed = typed.KebsPortingFixtures.testChildTypesOf[examples.EnumCakeAll.Level]
      assert(printed.contains("EnumCakeAll.Level.A"), s"unexpected children: $printed")
      assert(printed.contains("EnumCakeAll.Level.B"), s"unexpected children: $printed")
    }
  }

  group("Type.directChildren of an enum nested in a class instance") {

    test("children print with the instance the type is asked through, also for a generic enum") {
      val types = new examples.InstanceNestedEnums
      import types.Scope.*

      val mono = typed.KebsPortingFixtures.testChildTypesOf[Mono]
      assert(mono.contains("types.Scope.Mono.A"), s"unexpected children: $mono")
      assert(!mono.contains("InstanceNestedEnums.this"), s"unexpected children: $mono")

      val poly = typed.KebsPortingFixtures.testChildTypesOf[Poly[Int]]
      assert(poly.contains("types.Scope.Poly.B"), s"unexpected children: $poly")
      assert(!poly.contains("InstanceNestedEnums.this"), s"unexpected children: $poly")
    }
  }
}
