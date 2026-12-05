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
}
