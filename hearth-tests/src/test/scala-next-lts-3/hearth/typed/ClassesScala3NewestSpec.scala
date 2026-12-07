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

    group("aliased, nested and large named tuples") {
      import ClassesFixtures.{testClassViewKind, testNamedTupleConstructRoundTrip, testNamedTupleRebuild}

      test("aliases to named tuples (alias of an alias) keep the NamedTuple view and construct") {
        testClassViewKind[ClassesScala3NewestSpec.PersonTupleAlias] <==> "NamedTuple"
        testClassViewKind[ClassesScala3NewestSpec.PersonTupleAliasOfAlias] <==> "NamedTuple"
        testNamedTupleRebuild[ClassesScala3NewestSpec.PersonTupleAliasOfAlias]((name = "amy", age = 7)) <==> Data.map(
          "fields" -> Data("(name: java.lang.String, age: scala.Int)"),
          "fieldValues" -> Data("name=amy, age=7"),
          "constructedEqualsExpected" -> Data(true)
        )
      }

      test("named tuple with the values type behind an alias (tuple alias, cons-chain alias, alias of that)") {
        testNamedTupleRebuild[ClassesScala3NewestSpec.PersonAliasedValues]((name = "amy", age = 7)) <==> Data.map(
          "fields" -> Data("(name: java.lang.String, age: scala.Int)"),
          "fieldValues" -> Data("name=amy, age=7"),
          "constructedEqualsExpected" -> Data(true)
        )
        testNamedTupleRebuild[ClassesScala3NewestSpec.PersonConsAliasValues]((a = 1, b = "x")) <==> Data.map(
          "fields" -> Data("(a: scala.Int, b: java.lang.String)"),
          "fieldValues" -> Data("a=1, b=x"),
          "constructedEqualsExpected" -> Data(true)
        )
        testNamedTupleRebuild[ClassesScala3NewestSpec.PersonAliasedValuesAlias]((name = "amy", age = 7)) <==> Data.map(
          "fields" -> Data("(name: java.lang.String, age: scala.Int)"),
          "fieldValues" -> Data("name=amy, age=7"),
          "constructedEqualsExpected" -> Data(true)
        )
      }

      test("named tuples nested in an object and in a class (incl. From of a nested case class)") {
        testClassViewKind[ClassesScala3NewestSpec.Nested.T] <==> "NamedTuple"
        testNamedTupleRebuild[ClassesScala3NewestSpec.Nested.T]((a = 1, b = "x")) <==> Data.map(
          "fields" -> Data("(a: scala.Int, b: java.lang.String)"),
          "fieldValues" -> Data("a=1, b=x"),
          "constructedEqualsExpected" -> Data(true)
        )
        testClassViewKind[ClassesScala3NewestSpec.Nested.FromCC] <==> "NamedTuple"
        testNamedTupleRebuild[ClassesScala3NewestSpec.Nested.FromCC]((a = 1, b = "x")) <==> Data.map(
          "fields" -> Data("(a: scala.Int, b: java.lang.String)"),
          "fieldValues" -> Data("a=1, b=x"),
          "constructedEqualsExpected" -> Data(true)
        )
        val outer = new ClassesScala3NewestSpec.OuterClass
        testClassViewKind[outer.T] <==> "NamedTuple"
        testNamedTupleRebuild[outer.T]((x = 3)) <==> Data.map(
          "fields" -> Data("(x: scala.Int)"),
          "fieldValues" -> Data("x=3"),
          "constructedEqualsExpected" -> Data(true)
        )
      }

      test("named tuple with a named tuple field") {
        testNamedTupleRebuild[ClassesScala3NewestSpec.OuterNT]((a = 1, inner = (x = 2, y = "s"))) <==> Data.map(
          "fields" -> Data(
            """(a: scala.Int, inner: scala.NamedTuple.NamedTuple[scala.Tuple2["x", "y"], scala.Tuple2[scala.Int, java.lang.String]])"""
          ),
          "fieldValues" -> Data("a=1, inner=(2,s)"),
          "constructedEqualsExpected" -> Data(true)
        )
      }

      test("arity boundary: 22 fields, literal Tuple22 values (TupleN path)") {
        testNamedTupleConstructRoundTrip[ClassesScala3NewestSpec.Big22Tuple] <==> (1 to 22)
          .map(i => s"f$i=42")
          .mkString(", ")
      }

      test("arity boundary: 23 fields, literal cons-chain values (Tuple.fromArray path)") {
        testNamedTupleConstructRoundTrip[ClassesScala3NewestSpec.Big23Tuple] <==> (1 to 23)
          .map(i => s"f$i=42")
          .mkString(", ")
      }

      test("arity boundary: 22 fields, cons-chain values from From[case class] (TupleN path)") {
        testNamedTupleConstructRoundTrip[ClassesScala3NewestSpec.Big22FromCC] <==> (1 to 22)
          .map(i => s"f$i=42")
          .mkString(", ")
      }

      test("arity boundary: 23 fields, cons-chain values from From[case class] (Tuple.fromArray path)") {
        testNamedTupleConstructRoundTrip[ClassesScala3NewestSpec.Big23FromCC] <==> (1 to 23)
          .map(i => s"f$i=42")
          .mkString(", ")
      }

      test("arity boundary: 23 fields keep their order when rebuilt from a distinct-values inline literal") {
        // the fixture val-binds the expected value, so passing a wide inline literal here must not
        // blow the 64 KB method limit despite the value being referenced once per field
        testNamedTupleRebuild[ClassesScala3NewestSpec.Big23FromCC](
          f1 = 1,
          f2 = 2,
          f3 = 3,
          f4 = 4,
          f5 = 5,
          f6 = 6,
          f7 = 7,
          f8 = 8,
          f9 = 9,
          f10 = 10,
          f11 = 11,
          f12 = 12,
          f13 = 13,
          f14 = 14,
          f15 = 15,
          f16 = 16,
          f17 = 17,
          f18 = 18,
          f19 = 19,
          f20 = 20,
          f21 = 21,
          f22 = 22,
          f23 = 23
        ) <==> Data
          .map(
            "fields" -> Data((1 to 23).map(i => s"f$i: scala.Int").mkString("(", ", ", ")")),
            "fieldValues" -> Data((1 to 23).map(i => s"f$i=$i").mkString(", ")),
            "constructedEqualsExpected" -> Data(true)
          )
      }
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

  // aliases to named tuples (alias of an alias)
  type PersonTupleAlias = PersonTuple
  type PersonTupleAliasOfAlias = PersonTupleAlias

  // named tuple with the values type behind an alias: of a plain tuple, of a cons chain, and an alias of that
  type StringIntTuple = (String, Int)
  type PersonAliasedValues = scala.NamedTuple.NamedTuple[("name", "age"), StringIntTuple]
  type IntStringCons = Int *: String *: EmptyTuple
  type PersonConsAliasValues = scala.NamedTuple.NamedTuple[("a", "b"), IntStringCons]
  type PersonAliasedValuesAlias = PersonAliasedValues

  // named tuples nested in an object and in a class
  object Nested {
    type T = (a: Int, b: String)
    case class CC(a: Int, b: String)
    type FromCC = scala.NamedTuple.From[CC]
  }
  class OuterClass {
    type T = (x: Int)
  }

  // named tuple with a named tuple field
  type InnerNT = (x: Int, y: String)
  type OuterNT = (a: Int, inner: InnerNT)

  // arity boundary: 22 is the last TupleN, 23+ goes through Tuple.fromArray + cast
  case class Big22(
      f1: Int,
      f2: Int,
      f3: Int,
      f4: Int,
      f5: Int,
      f6: Int,
      f7: Int,
      f8: Int,
      f9: Int,
      f10: Int,
      f11: Int,
      f12: Int,
      f13: Int,
      f14: Int,
      f15: Int,
      f16: Int,
      f17: Int,
      f18: Int,
      f19: Int,
      f20: Int,
      f21: Int,
      f22: Int
  )
  case class Big23(
      f1: Int,
      f2: Int,
      f3: Int,
      f4: Int,
      f5: Int,
      f6: Int,
      f7: Int,
      f8: Int,
      f9: Int,
      f10: Int,
      f11: Int,
      f12: Int,
      f13: Int,
      f14: Int,
      f15: Int,
      f16: Int,
      f17: Int,
      f18: Int,
      f19: Int,
      f20: Int,
      f21: Int,
      f22: Int,
      f23: Int
  )
  type Big22Tuple = (
      f1: Int,
      f2: Int,
      f3: Int,
      f4: Int,
      f5: Int,
      f6: Int,
      f7: Int,
      f8: Int,
      f9: Int,
      f10: Int,
      f11: Int,
      f12: Int,
      f13: Int,
      f14: Int,
      f15: Int,
      f16: Int,
      f17: Int,
      f18: Int,
      f19: Int,
      f20: Int,
      f21: Int,
      f22: Int
  )
  type Big23Tuple = (
      f1: Int,
      f2: Int,
      f3: Int,
      f4: Int,
      f5: Int,
      f6: Int,
      f7: Int,
      f8: Int,
      f9: Int,
      f10: Int,
      f11: Int,
      f12: Int,
      f13: Int,
      f14: Int,
      f15: Int,
      f16: Int,
      f17: Int,
      f18: Int,
      f19: Int,
      f20: Int,
      f21: Int,
      f22: Int,
      f23: Int
  )
  type Big22FromCC = scala.NamedTuple.From[Big22]
  type Big23FromCC = scala.NamedTuple.From[Big23]
}
