package hearth
package typed

import hearth.data.Data

/** NamedTuple class view tests — only compiled on Scala 3.7+ (scala-next-lts-3 source set).
  *
  * Macro implementation is in [[ClassesFixturesImpl]]
  */
final class ClassesScala3NewestSpec extends MacroSuite {

  group("trait typed.Classes") {

    group("class: Class[A], returns preprocessed class") {
      import ClassesFixtures.testClass

      test("for named tuple (Scala 3.7+)") {

        testClass[(name: String, age: Int)](
          "clone",
          "equals",
          "finalize",
          "getClass",
          "hashCode",
          "notify",
          "notifyAll",
          "toString",
          "wait",
          "asInstanceOf",
          "isInstanceOf",
          "synchronized",
          "==",
          "!=",
          "eq",
          "ne",
          "##",
          // Tuple-specific methods
          "*:",
          "++",
          ":*",
          "apply",
          "head",
          "init",
          "last",
          "tail",
          "toList",
          "toArray",
          "toIArray",
          "size",
          "drop",
          "take",
          "splitAt",
          "zip",
          "map",
          "reverse",
          // Product methods
          "productArity",
          "productElement",
          "productElementName",
          "productElementNames",
          "productIterator",
          "productPrefix",
          "canEqual",
          // _1/_2 from Tuple2
          "_1",
          "_2",
          "swap",
          "copy"
        ) <==> Data.map(
          "commons" -> Data.map(
            "constructors" -> Data.list(Data("(name: java.lang.String, age: scala.Int)")),
            "methods" -> Data.list() // all excluded above
          ),
          "asSingleton" -> Data("<no singleton>"),
          "asNamedTuple" -> Data.map(
            "fields" -> Data("(name: java.lang.String, age: scala.Int)")
          ),
          "asCaseClass" -> Data("<no case class>"),
          "asEnum" -> Data("<no enum>"),
          "asJavaBean" -> Data("<no java bean>")
        )
      }
    }

    test("NamedTuple[A].{construct and fields} should construct a named tuple and expose fields") {
      import ClassesFixtures.testNamedTupleConstructAndFields

      val result = testNamedTupleConstructAndFields[(name: String, age: Int)]
      assert(result.contains("fields: (name: java.lang.String, age: scala.Int)"), s"Unexpected fields: $result")
      assert(result.contains("construct:"), s"Expected construct result: $result")
      assert(!result.contains("<no named tuple>"), s"Expected named tuple to be parsed: $result")
      assert(!result.contains("<failed"), s"Expected successful construction: $result")
    }

    test("NamedTuple round-trip: construct and extract field values at runtime") {
      import ClassesFixtures.testNamedTupleConstructRoundTrip

      testNamedTupleConstructRoundTrip[(name: String, age: Int)] <==> "name=hello, age=42"
    }

    test("Class.apply picks the NamedTuple view for a named tuple") {
      import ClassesFixtures.testClassViewKind

      testClassViewKind[(name: String, age: Int)] <==> "NamedTuple"
      testClassViewKind[ClassesScala3NewestSpec.PersonTuple] <==> "NamedTuple"
    }

    test("NamedTuple round-trip for a single-field named tuple and a type alias of a named tuple") {
      import ClassesFixtures.testNamedTupleConstructRoundTrip

      testNamedTupleConstructRoundTrip[(only: Int)] <==> "only=42"
      testNamedTupleConstructRoundTrip[ClassesScala3NewestSpec.PersonTuple] <==> "name=hello, age=42"
    }

    test("NamedTuple of a recursive type alias of a named tuple, whose field mentions the alias") {
      import ClassesFixtures.{testClassViewKind, testNamedTupleRebuild}
      import examples.recursivenamedtuples.RecursiveNamedTuple

      testClassViewKind[RecursiveNamedTuple] <==> "NamedTuple"
      testNamedTupleRebuild[RecursiveNamedTuple]((value = 1, next = Some((value = 2, next = None)))) <==> Data.map(
        "fields" -> Data(
          "(value: scala.Int, next: scala.Option[hearth.examples.recursivenamedtuples.RecursiveNamedTuple])"
        ),
        "fieldValues" -> Data("value=1, next=Some((2,None))"),
        "constructedEqualsExpected" -> Data(true)
      )
    }

    test("NamedTuple fields keep declaration order") {
      import ClassesFixtures.testNamedTupleConstructRoundTrip

      testNamedTupleConstructRoundTrip[(zeta: Int, alpha: String)] <==> "zeta=42, alpha=hello"
    }

    test("NamedTuple round-trip for type-computed named tuples (values type is a `*:` cons chain)") {
      import ClassesFixtures.testNamedTupleConstructRoundTrip

      testNamedTupleConstructRoundTrip[ClassesScala3NewestSpec.PersonFromCaseClass] <==> "name=hello, age=42"
      testNamedTupleConstructRoundTrip[ClassesScala3NewestSpec.PersonFromNamesDropNames] <==> "name=hello, age=42"
      testNamedTupleConstructRoundTrip[ClassesScala3NewestSpec.PersonMappedValues] <==> "name=hello, age=42"
      testNamedTupleConstructRoundTrip[ClassesScala3NewestSpec.PersonConsValues] <==> "name=hello, age=42"
    }

    test("Class.apply picks the NamedTuple view for a type-computed named tuple") {
      import ClassesFixtures.testClassViewKind

      testClassViewKind[ClassesScala3NewestSpec.PersonFromCaseClass] <==> "NamedTuple"
    }

    test("NamedTuple[A].{construct and fields} should return <no named tuple> for non-named-tuple types") {
      import ClassesFixtures.testNamedTupleConstructAndFields

      testNamedTupleConstructAndFields[String] <==> "<no named tuple>"
    }
  }
}

object ClassesScala3NewestSpec {

  type PersonTuple = (name: String, age: Int)

  case class Person(name: String, age: Int)

  // NamedTuple types computed at the type level reduce their values type argument to a `*:` cons chain,
  // unlike the TupleN values of a literal named tuple.
  type PersonFromCaseClass = scala.NamedTuple.From[Person]
  type PersonFromNamesDropNames =
    scala.NamedTuple.NamedTuple[scala.NamedTuple.Names[PersonFromCaseClass], scala.NamedTuple.DropNames[
      PersonFromCaseClass
    ]]
  type PersonMappedValues = scala.NamedTuple.NamedTuple[("name", "age"), Tuple.Map[(String, Int), [X] =>> X]]
  type PersonConsValues = scala.NamedTuple.NamedTuple[("name", "age"), String *: Int *: EmptyTuple]
}
