package hearth
package typed

import hearth.data.Data
import hearth.examples.enumcases.*

final class EnumCasesSpec extends MacroSuite {

  import ClassesFixtures.*

  private def cases(names: String*): Data = Data(names.toList.map(name => Data(s"hearth.examples.enumcases.$name")))

  group("Enum.cases") {

    test("keeps nested sealed types with an instance, or expands them, also on many levels") {
      ClassesFixtures.testEnumCases[Bird] <==> Data.map(
        "direct" -> cases("Bird.Flightless", "Bird.Parrot"),
        "withoutInstance" -> cases("Bird.Kiwi.type", "Bird.Penguin", "Bird.Parrot"),
        "leaves" -> cases("Bird.Kiwi.type", "Bird.Penguin", "Bird.Parrot"),
        "expandedTwice" -> Data(true)
      )
    }

    test("removes a subtype which is already covered by its supertype's case") {
      ClassesFixtures.testEnumCases[Diamond] <==> Data.map(
        "direct" -> cases("Diamond.Left", "Diamond.Right"),
        "withoutInstance" -> cases("Diamond.Both", "Diamond.OnlyLeft", "Diamond.OnlyRight"),
        "leaves" -> cases("Diamond.Both", "Diamond.OnlyLeft", "Diamond.OnlyRight"),
        "expandedTwice" -> Data(true)
      )
    }

    test("leaves a case for the instances of an expanded non-abstract sealed class") {
      ClassesFixtures.testEnumCases[WithConcrete] <==> Data.map(
        "direct" -> cases("WithConcrete.Other", "WithConcrete.Parent"),
        "withoutInstance" -> cases("WithConcrete.Other", "WithConcrete.Child", "WithConcrete.Parent (remainder)"),
        "leaves" -> cases("WithConcrete.Other", "WithConcrete.Child", "WithConcrete.Parent (remainder)"),
        "expandedTwice" -> Data(true)
      )
    }

    test("leaves a case for the instances of the type itself, when it is a non-abstract sealed class") {
      ClassesFixtures.testEnumCases[WithConcrete.Parent] <==> Data.map(
        "direct" -> cases("WithConcrete.Child", "WithConcrete.Parent (remainder)"),
        "withoutInstance" -> cases("WithConcrete.Child", "WithConcrete.Parent (remainder)"),
        "leaves" -> cases("WithConcrete.Child", "WithConcrete.Parent (remainder)"),
        "expandedTwice" -> Data(true)
      )
    }

    test("lists all the subtypes sharing a simple name") {
      ClassesFixtures.testEnumCases[SameNames] <==> Data.map(
        "direct" -> cases("SameNames.Green", "SameNames.Outer.Green"),
        "withoutInstance" -> cases("SameNames.Green", "SameNames.Outer.Green"),
        "leaves" -> cases("SameNames.Green", "SameNames.Outer.Green"),
        "expandedTwice" -> Data(true)
      )
    }

    test("keeps abstract classes which are not sealed as leaves") {
      ClassesFixtures.testEnumCases[WithOpenLeaf] <==> Data.map(
        "direct" -> cases("WithOpenLeaf.Nested"),
        "withoutInstance" -> cases("WithOpenLeaf.Closed", "WithOpenLeaf.Open"),
        "leaves" -> cases("WithOpenLeaf.Closed", "WithOpenLeaf.Open"),
        "expandedTwice" -> Data(true)
      )
    }

    test("skips the subtypes which are impossible for known type arguments") {
      ClassesFixtures.testEnumCases[Gadt[Int]] <==> Data.map(
        "direct" -> cases("Gadt.IntLit", "Gadt.Wrapped[scala.Int]"),
        "withoutInstance" -> cases("Gadt.IntLit", "Gadt.Wrapped[scala.Int]"),
        "leaves" -> cases("Gadt.IntLit", "Gadt.Wrapped[scala.Int]"),
        "expandedTwice" -> Data(true)
      )
    }

    test("keeps all the subtypes when type arguments are not known") {
      def code[A] = ClassesFixtures.testEnumCases[Gadt[A]]
      code[Int] <==> Data.map(
        "direct" -> cases("Gadt.IntLit", "Gadt.StringLit", "Gadt.Wrapped[A]"),
        "withoutInstance" -> cases("Gadt.IntLit", "Gadt.StringLit", "Gadt.Wrapped[A]"),
        "leaves" -> cases("Gadt.IntLit", "Gadt.StringLit", "Gadt.Wrapped[A]"),
        "expandedTwice" -> Data(true)
      )
    }

    test("applies type arguments to the children of nested generic types") {
      ClassesFixtures.testEnumCases[Covariant[Int]] <==> Data.map(
        "direct" -> cases("Covariant.Empty.type", "Covariant.NonEmpty[scala.Int]"),
        "withoutInstance" -> cases("Covariant.Empty.type", "Covariant.One[scala.Int]", "Covariant.Two[scala.Int]"),
        "leaves" -> cases("Covariant.Empty.type", "Covariant.One[scala.Int]", "Covariant.Two[scala.Int]"),
        "expandedTwice" -> Data(true)
      )
    }
  }

  group("Enum.Cases.withRemainders") {

    test("lets a non-abstract sealed class be handled as a class which is not sealed") {
      def code(value: WithSealedCaseClass) = testEnumMatchOnWithRemainders(value, false)
      code(WithSealedCaseClass.Base(1)) <==> "Base with fields: value"
      code(new WithSealedCaseClass.Extended("a")) <==> "Extended: Extended(a)"
      code(WithSealedCaseClass.Other(1)) <==> "Other: Other(1)"
    }

    test("returns the reason when a class is not supported") {
      def code(value: WithConcrete) = testEnumMatchOnWithRemainders(value, false)
      code(WithConcrete.Other(1)).takeWhile(_ != ',') <==>
        "<failed: hearth.examples.enumcases.WithConcrete.Parent: a sealed class that is not abstract can have instances which are none of its subtypes"
    }

    test("returns the reason also when nothing was decided, and leaves the control to the caller") {
      def code(value: WithConcrete) = testEnumMatchOnFailureInMio(value)
      code(WithConcrete.Other(1)) <==> Data.map(
        "recovered" -> Data("recovered"),
        "combined" -> Data(List(Data("hearth.examples.enumcases.WithConcrete.Parent"), Data("other error"))),
        "handled cases" -> Data(0),
        "same reason without a match" -> Data(true)
      )
    }

    test("can skip the case, then such an instance is a MatchError") {
      @scala.annotation.nowarn("msg=match may not be exhaustive")
      def code(value: WithConcrete) = testEnumMatchOnWithRemainders(value, true)
      code(WithConcrete.Child(1)) <==> "Child: Child(1)"
      code(WithConcrete.Other(1)) <==> "Other: Other(1)"
      val _ = intercept[MatchError](code(new WithConcrete.Parent(1)))
    }
  }

  group("Enum.Cases.groupWhere") {

    test("adds to existing groups, next to the other operations") {
      val pkg = "hearth.examples.enumcases"
      testEnumCasesGrouping[Animal] <==> Data.map(
        "expandable" -> cases("Bird"),
        "added to a group" -> Data(
          s"Cases($pkg.Bird, $pkg.Animal.Cat, group($pkg.Animal.Dog | $pkg.Animal.Ghost.type | $pkg.Animal.shadow.type))"
        ),
        "requested subtype leaves its group" -> Data(
          s"Cases($pkg.Animal.Dog, $pkg.Bird, $pkg.Animal.Cat, group($pkg.Animal.Ghost.type | $pkg.Animal.shadow.type))"
        ),
        "expanded next to a group" -> Data(5),
        "equal when split the same way" -> Data(true),
        "different when grouped" -> Data(true)
      )
    }

    test("fails when the groups cannot be matched in any order") {
      val message = testEnumCasesWithImpossibleGroups[TwoConcrete]
      message.takeWhile(_ != ',') <==> "Cases cannot be matched in any order"
      assert(message.contains("first(") && message.contains("second("))
    }
  }

  group("MatchCase.anyOf") {

    test("matches any of the stable values, also of nested alternatives") {
      List(1, 2, 3, 4).map(value => testMatchCaseAnyOf(value, 1, 1)) ==>
        List("any of: 1", "any of: 2", "any of: 3", "other: 4")
    }

    test("fails for a value that has to be compared in a guard") {
      testMatchCaseAnyOf(1, 1, scala.util.Random.nextInt()) <==> "MatchCase.anyOf"
    }
  }

  group("Enum.Cases.caseOf") {

    test("finds the case handling a subtype") {
      testEnumCaseOf[Bird, Bird.Penguin] <==> Data.map(
        "direct" -> Data("hearth.examples.enumcases.Bird.Flightless"),
        "leaves" -> Data("hearth.examples.enumcases.Bird.Penguin"),
        "grouped" -> Data(
          "all(hearth.examples.enumcases.Bird.Kiwi.type | hearth.examples.enumcases.Bird.Penguin | hearth.examples.enumcases.Bird.Parrot)"
        )
      )
    }

    test("finds the case for instances of an expanded non-abstract sealed class") {
      testEnumCaseOf[WithConcrete, WithConcrete.Parent] <==> Data.map(
        "direct" -> Data("hearth.examples.enumcases.WithConcrete.Parent"),
        "leaves" -> Data("hearth.examples.enumcases.WithConcrete.Parent (remainder)"),
        "grouped" -> Data(
          "all(hearth.examples.enumcases.WithConcrete.Other | hearth.examples.enumcases.WithConcrete.Child | hearth.examples.enumcases.WithConcrete.Parent (remainder))"
        )
      )
    }

    test("finds none for a type handled by several cases") {
      testEnumCaseOf[Bird, Bird.Flightless] <==> Data.map(
        "direct" -> Data("hearth.examples.enumcases.Bird.Flightless"),
        "leaves" -> Data("<none>"),
        "grouped" -> Data("<none>")
      )
    }
  }

  group("Enum.{matchOn and parMatchOn} with cases") {

    test("use the instance of a nested sealed trait for all its subtypes") {
      def code(value: Animal) = testEnumMatchOnWithInstances(value)
      code(Animal.Dog("rex")) <==> "Dog: Dog(rex)"
      code(Animal.Ghost) <==> "Ghost: Ghost"
      code(Animal.shadow) <==> "shadow: shadow"
      code(Bird.Penguin(1)) <==> "bird(Penguin(1))"
      code(Bird.Kiwi) <==> "bird(Kiwi)"
      code(Bird.Parrot(3)) <==> "bird(Parrot(3))"
    }

    test("match the instances of an expanded non-abstract sealed class") {
      def code(value: WithConcrete) = testEnumMatchOnWithInstances(value)
      code(WithConcrete.Child(1)) <==> "Child: Child(1)"
      code(new WithConcrete.Parent(2)) <==> "Parent: Parent(2)"
      code(WithConcrete.Other(3)) <==> "Other: Other(3)"

      def root(value: WithConcrete.Parent) = testEnumMatchOnWithInstances(value)
      root(WithConcrete.Child(1)) <==> "Child: Child(1)"
      root(new WithConcrete.Parent(2)) <==> "Parent: Parent(2)"
    }

    test("match all the subtypes sharing a simple name") {
      def code(value: SameNames) = testEnumMatchOnWithInstances(value)
      code(SameNames.Outer.Green(1)) <==> "Green: Green(1)"
      code(SameNames.Green("a")) <==> "Green: Green(a)"
    }

    test("match subclasses of a not sealed leaf") {
      def code(value: WithOpenLeaf) = testEnumMatchOnWithInstances(value)
      code(new OpenLeafImpl) <==> "Open: OpenLeafImpl"
      code(WithOpenLeaf.Closed(1)) <==> "Closed: Closed(1)"
    }

    test("match all the subtypes of a type with not known type arguments") {
      def code[A](value: Gadt[A]) = testEnumMatchOnWithInstances(value)
      code(Gadt.IntLit(1)) <==> "IntLit: IntLit(1)"
      code(Gadt.StringLit("a")) <==> "StringLit: StringLit(a)"
      code(Gadt.Wrapped(1.5)) <==> "Wrapped: Wrapped(1.5)"
    }

    test("match the narrower of the requested types first, whatever their order") {
      def wideFirst(value: Animal) = testEnumMatchOnWithCasesFor[Animal, Bird, Bird.Penguin](value)
      wideFirst(Bird.Penguin(1)) <==> "Penguin: Penguin(1)"
      wideFirst(Bird.Parrot(1)) <==> "Bird: Parrot(1)"
      wideFirst(Animal.Ghost) <==> "Ghost: Ghost"

      def narrowFirst(value: Animal) = testEnumMatchOnWithCasesFor[Animal, Bird.Penguin, Bird](value)
      narrowFirst(Bird.Penguin(1)) <==> "Penguin: Penguin(1)"
      narrowFirst(Bird.Parrot(1)) <==> "Bird: Parrot(1)"
    }

    test("match a requested type which is the whole enum, and ignore an unrelated one") {
      def code(value: Animal) = testEnumMatchOnWithCasesFor[Animal, Animal, String](value)
      code(Animal.Dog("rex")) <==> "Animal: Dog(rex)"
      code(Bird.Kiwi) <==> "Animal: Kiwi"
    }

    test("match groups of classes and of singletons, next to the cases which are not grouped") {
      def code(value: Animal) = testEnumMatchOnWithGroups[Animal, Named](value)
      code(Animal.Dog("rex")) <==> "common as common: Dog(rex)"
      code(Animal.Cat("tom", 9)) <==> "common as common: Cat(tom,9)"
      code(Animal.Ghost) <==> "singletons: Ghost"
      code(Animal.shadow) <==> "singletons: shadow"
      code(Bird.Kiwi) <==> "singletons: Kiwi"
      code(Bird.Parrot(1)) <==> "Parrot: Parrot(1)"
    }

    test("name the matched values like the subtypes, starting with a lowercase letter") {
      def code(value: Animal) = testEnumMatchedValueNames(value)
      code(Animal.Dog("rex")).takeWhile(_ != '$') <==> "dog"
      code(Bird.Kiwi).takeWhile(_ != '$') <==> "bird"

      def acronyms(value: Acronyms) = testEnumMatchedValueNames(value)
      acronyms(Acronyms.JSON(1)).takeWhile(_ != '$') <==> "json"
      acronyms(Acronyms.XMLNode(1)).takeWhile(_ != '$') <==> "xmlNode"
    }

    test("match a group of Enumeration values") {
      def code(value: examples.enums.WeekDay.Value) =
        testEnumMatchOnWithGroups[examples.enums.WeekDay.Value, Named](value)
      code(examples.enums.WeekDay.Tue) <==> "singletons: Tue"
    }
  }

  group("Enum.parMatchCases") {

    test("lets the type of the match depend on all the cases") {
      def many(value: Animal): Any = testEnumParMatchCases(value)
      many(Bird.Kiwi) ==> "1 of 7"
      def few(value: SameNames): Any = testEnumParMatchCases(value)
      few(SameNames.Green("a")) ==> 1
    }
  }
}
