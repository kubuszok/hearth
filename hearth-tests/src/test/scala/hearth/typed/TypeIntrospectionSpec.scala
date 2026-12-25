package hearth
package typed

import hearth.data.Data
import hearth.examples.intersections.And
import hearth.examples.typeintrospection.*

import scala.annotation.unused

/** Macro implementation is in [[TypesFixturesImpl]] */
final class TypeIntrospectionSpec extends MacroSuite {

  group("trait typed.Types") {

    group("methods: Type.typeMember, expected behavior") {
      import TypesFixtures.testTypeMembers

      test("for an object fixing the abstract type members of its parent") {
        testTypeMembers[StringDerivation.type] <==> Data.map(
          "Context" -> Data("java.lang.String"),
          "Result[Int]" -> Data("scala.util.Either[java.lang.String, scala.Int]"),
          "Bounded" -> Data("scala.collection.immutable.List[scala.Int]"),
          "Inner" -> Data("<none>"),
          "Missing" -> Data("<none>")
        )
      }

      test("for a class fixing the type members with its type parameter") {
        testTypeMembers[ParametrizedDerivation[Long]] <==> Data.map(
          "Context" -> Data("scala.Long"),
          "Result[Int]" -> Data("scala.collection.immutable.Map[scala.Long, scala.Int]"),
          "Bounded" -> Data("scala.Option[scala.Long]"),
          "Inner" -> Data("<none>"),
          "Missing" -> Data("<none>")
        )
      }

      test("for a refinement fixing the type members") {
        testTypeMembers[Refinements.IntDerivation] <==> Data.map(
          "Context" -> Data("scala.Int"),
          "Result[Int]" -> Data("scala.collection.immutable.Vector[scala.Int]"),
          "Bounded" -> Data("<none>"),
          "Inner" -> Data("<none>"),
          "Missing" -> Data("<none>")
        )
      }

      test("for the type declaring abstract type members") {
        testTypeMembers[Derivation] <==> Data.map(
          "Context" -> Data("<none>"),
          "Result[Int]" -> Data("<none>"),
          "Bounded" -> Data("<none>"),
          "Inner" -> Data("<none>"),
          "Missing" -> Data("<none>")
        )
      }

      test("for a value of a type fixing the type members, through its singleton type") {
        @unused val derivation = new ParametrizedDerivation[Short]
        testTypeMembers[derivation.type] <==> Data.map(
          "Context" -> Data("scala.Short"),
          "Result[Int]" -> Data("scala.collection.immutable.Map[scala.Short, scala.Int]"),
          "Bounded" -> Data("scala.Option[scala.Short]"),
          "Inner" -> Data("<none>"),
          "Missing" -> Data("<none>")
        )
      }

      test("for a value of a refinement fixing the type members, through its singleton type") {
        testTypeMembers[SingletonValues.intDerivation.type] <==> Data.map(
          "Context" -> Data("scala.Int"),
          "Result[Int]" -> Data("scala.collection.immutable.Vector[scala.Int]"),
          "Bounded" -> Data("<none>"),
          "Inner" -> Data("<none>"),
          "Missing" -> Data("<none>")
        )
      }
    }

    group("methods: Type.{isClass, isAbstract, isFinal, isSealed, isCase, isObject, ...}, of a singleton type") {
      import TypesFixtures.testFlags

      test("the singleton type of a value has the flags of the value's type") {
        testFlags[SingletonValues.intDerivation.type] <==> testFlags[Refinements.IntDerivation]
        testFlags[SingletonValues.leftAndRight.type] <==> testFlags[And[Left, Right]]
      }
    }

    group("methods: Type.{isClass, isTrait, isAbstract, isFinal, isSealed, isCase, isObject, ...} of a wildcard") {
      import TypesFixtures.testKindFlagsOfWildcard

      val notAClass = Data.map(
        "Type.isClass" -> Data(false),
        "Type.isTrait" -> Data(false),
        "Type.isAbstract" -> Data(false),
        "Type.isFinal" -> Data(false),
        "Type.isSealed" -> Data(false),
        "Type.isCase" -> Data(false),
        "Type.isCaseClass" -> Data(false),
        "Type.isObject" -> Data(false),
        "Type.isVal" -> Data(false),
        "Type.isJavaEnum" -> Data(false),
        "Type.isJavaEnumValue" -> Data(false),
        "Type.isEnumeration" -> Data(false),
        "Type.isOpaqueType" -> Data(false),
        "Type.isProperType" -> Data(false)
      )

      test("a wildcard bounded by a class, a trait, an object or an enumeration value is none of them") {
        testKindFlagsOfWildcard[WildcardLeaf] <==> notAClass
        testKindFlagsOfWildcard[WildcardParent] <==> notAClass
        testKindFlagsOfWildcard[WildcardObject.type] <==> notAClass
        testKindFlagsOfWildcard[Roundings.Value] <==> notAClass
        testKindFlagsOfWildcard[java.util.concurrent.TimeUnit] <==> notAClass
      }
    }

    group("methods: Type.symbolFullName, expected behavior") {
      import TypesFixtures.{testNamesPrinters, testSymbolFullName}

      test("for classes, nested classes and objects") {
        testSymbolFullName[TopLevel] <==> "hearth.examples.typeintrospection.TopLevel"
        testSymbolFullName[Container.NestedObject.DeeplyNested] <==>
          "hearth.examples.typeintrospection.Container.NestedObject.DeeplyNested"
        testSymbolFullName[Container.NestedObject.type] <==> "hearth.examples.typeintrospection.Container.NestedObject"
        testSymbolFullName[Container.CaseObject.type] <==> "hearth.examples.typeintrospection.Container.CaseObject"
      }

      test("for a class nested in a class, also referred to through an instance (unlike Type.fqcn)") {
        @unused val outer = new Outer
        testSymbolFullName[outer.Inner] <==> "hearth.examples.typeintrospection.Outer.Inner"
        testSymbolFullName[Outer#Inner] <==> "hearth.examples.typeintrospection.Outer.Inner"
        testNamesPrinters[outer.Inner] <==> Data.map(
          "Type.shortName" -> Data("Inner"),
          "Type.fqcn" -> Data("outer.Inner"),
          "Type.plainPrint" -> Data("outer.Inner"),
          "Type.prettyPrint" -> Data("outer.Inner")
        )
      }

      test("for aliases, applied types, built-in types and literal types") {
        testSymbolFullName[Container.Alias] <==> "java.util.ArrayList"
        testSymbolFullName[List[Int]] <==> "scala.collection.immutable.List"
        testSymbolFullName[Array[String]] <==> "scala.Array"
        testSymbolFullName[Int] <==> "scala.Int"
        testSymbolFullName[AnyRef] <==> "java.lang.Object"
        testSymbolFullName[String => Int] <==> "scala.Function1"
        testSymbolFullName[1] <==> "scala.Int"
        testSymbolFullName[SingletonValues.intDerivation.type] <==> "hearth.examples.typeintrospection.Derivation"
      }

      test("for types without a single named symbol") {
        def ofTypeParameter[T]: String = testSymbolFullName[T]
        ofTypeParameter[String] <==> "<none>"
        testSymbolFullName[And[Left, Right]] <==> "<none>"
      }
    }

    group("methods: Type.{intersectionMembers, intersectionOf}, expected behavior") {
      import TypesFixtures.{testIntersectionAndUnionMembers, testIntersectionOf}

      test("an intersection is decomposed into its members (nested ones flattened), and rebuilt from them") {
        testIntersectionAndUnionMembers[And[And[Left, Right], Third]] <==> Data.map(
          "Type.isIntersectionType" -> Data(true),
          "Type.intersectionMembers" -> Data.list(
            Data("hearth.examples.typeintrospection.Left"),
            Data("hearth.examples.typeintrospection.Right"),
            Data("hearth.examples.typeintrospection.Third")
          ),
          "Type.intersectionOf(members) =:= A" -> Data(true),
          "Type.isUnionType" -> Data(false),
          "Type.unionMembers" -> Data("<none>"),
          "Type.unionOf(members) =:= A" -> Data("<none>")
        )
      }

      test("a refinement and a class are not intersections") {
        val notAnIntersection = Data.map(
          "Type.isIntersectionType" -> Data(false),
          "Type.intersectionMembers" -> Data("<none>"),
          "Type.intersectionOf(members) =:= A" -> Data("<none>"),
          "Type.isUnionType" -> Data(false),
          "Type.unionMembers" -> Data("<none>"),
          "Type.unionOf(members) =:= A" -> Data("<none>")
        )
        testIntersectionAndUnionMembers[Refinements.IntDerivation] <==> notAnIntersection
        testIntersectionAndUnionMembers[TopLevel] <==> notAnIntersection
      }

      test("the singleton type of a value of an intersection is not an intersection") {
        testIntersectionAndUnionMembers[SingletonValues.leftAndRight.type] <==> Data.map(
          "Type.isIntersectionType" -> Data(false),
          "Type.intersectionMembers" -> Data("<none>"),
          "Type.intersectionOf(members) =:= A" -> Data("<none>"),
          "Type.isUnionType" -> Data(false),
          "Type.unionMembers" -> Data("<none>"),
          "Type.unionOf(members) =:= A" -> Data("<none>")
        )
      }

      test("an intersection is built from types") {
        testIntersectionOf[Left, Right, And[Left, Right]] <==> Data.map(
          "Type.intersectionOf(A, B) =:= A & B" -> Data(true),
          "Type.intersectionOf(A) =:= A" -> Data(true)
        )
      }
    }

    group("methods: Type.prefixObject, expected behavior") {
      import TypesFixtures.{testPrefixObject, testPrefixObjectClassName, testPrefixObjectEnumerationValues}

      def prefix(objectType: String): Data = Data.map(
        "Type.prefixObject" -> Data(objectType),
        "Type.directChildrenList" -> Data("<none>")
      )
      val roundings = "hearth.examples.typeintrospection.Roundings.type"
      val noPrefix = prefix("<none>")

      test("for an enumeration value type and its aliases, the enumeration object") {
        val expected = Data.map(
          "Type.prefixObject" -> Data(roundings),
          "Type.directChildrenList" -> Data.list(Data("Up"), Data("Down"), Data("Ceiling"), Data("Floor"))
        )
        testPrefixObject[Roundings.Value] <==> expected
        testPrefixObject[Roundings.Rounding] <==> expected
        testPrefixObject[PrefixAliases.ToRounding] <==> expected
      }

      test("for an enumeration read from the classpath") {
        testPrefixObject[scala.math.BigDecimal.RoundingMode.RoundingMode] <==> Data.map(
          "Type.prefixObject" -> Data("scala.math.BigDecimal.RoundingMode.type"),
          "Type.directChildrenList" -> Data.list(
            Data("UP"),
            Data("DOWN"),
            Data("CEILING"),
            Data("FLOOR"),
            Data("HALF_UP"),
            Data("HALF_DOWN"),
            Data("HALF_EVEN"),
            Data("UNNECESSARY")
          )
        )
      }

      test("for a type member of an object, also an inherited one and through an alias") {
        testPrefixObject[UserName.Type] <==> prefix("hearth.examples.typeintrospection.UserName.type")
        testPrefixObject[PrefixAliases.ToUserName] <==> prefix("hearth.examples.typeintrospection.UserName.type")
        testPrefixObject[InheritsT.T] <==> prefix("hearth.examples.typeintrospection.InheritsT.type")
        testPrefixObject[PrefixOuter.G[Int]] <==> prefix("hearth.examples.typeintrospection.PrefixOuter.type")
      }

      test("for a class nested in an object, also through an alias") {
        testPrefixObject[PrefixOuter.Inner] <==> prefix("hearth.examples.typeintrospection.PrefixOuter.type")
        testPrefixObject[PrefixAliases.ToInner] <==> prefix("hearth.examples.typeintrospection.PrefixOuter.type")
        testPrefixObject[PrefixOuter.Deep.C] <==> prefix("hearth.examples.typeintrospection.PrefixOuter.Deep.type")
      }

      test("for the singleton type of a value in an object, the object") {
        testPrefixObject[SingletonValues.intDerivation.type] <==>
          prefix("hearth.examples.typeintrospection.SingletonValues.type")
      }

      test("for an object nested in an object, the outer object") {
        testPrefixObject[PrefixOuter.Deep.type] <==> prefix("hearth.examples.typeintrospection.PrefixOuter.type")
      }

      test("for a type written inside the object, the object referred to by its path") {
        PrefixFromInside.prefixOfKind <==> Data.map(
          "Type.prefixObject" -> Data("hearth.typed.PrefixFromInside.type"),
          "Type.directChildrenList" -> Data.list(Data("First"), Data("Second"))
        )
        PrefixFromInside.prefixOfInner <==> prefix("hearth.typed.PrefixFromInside.type")
      }

      test("for a type whose prefix is a package") {
        testPrefixObject[TopLevel] <==> noPrefix
        testPrefixObject[java.util.ArrayList[Int]] <==> noPrefix
      }

      test("for the enumeration object itself, whose prefix is a package") {
        testPrefixObject[Roundings.type] <==> Data.map(
          "Type.prefixObject" -> Data("<none>"),
          "Type.directChildrenList" -> Data.list(Data("Up"), Data("Down"), Data("Ceiling"), Data("Floor"))
        )
      }

      test("for an alias that dealiases to a type whose prefix is a package") {
        testPrefixObject[PrefixOuter.F[Int]] <==> noPrefix
      }

      test("for a type whose prefix is not an object") {
        val outer = new Outer
        @unused val inner = new outer.Inner
        testPrefixObject[outer.Inner] <==> noPrefix
        testPrefixObject[Outer#Inner] <==> noPrefix
        testPrefixObject[java.util.Map.Entry[String, Int]] <==> noPrefix
      }

      test("the object can be used in the generated code") {
        testPrefixObjectClassName[PrefixOuter.Deep.C] <==> "hearth.examples.typeintrospection.PrefixOuter$Deep$"
        testPrefixObjectClassName[UserName.Type] <==> "hearth.examples.typeintrospection.UserName$"
        PrefixFromInside.classNameOfKindPrefix <==> "hearth.typed.PrefixFromInside$"
        testPrefixObjectClassName[TopLevel] <==> "<none>"
      }

      test("the enumeration object can be upcast to Enumeration and used in the generated code") {
        testPrefixObjectEnumerationValues[Roundings.Rounding] ==> List("Up", "Down", "Ceiling", "Floor")
        PrefixFromInside.valuesOfKind ==> List("First", "Second")
      }
    }

    group("JVM enum classes: Type.isJavaEnum combined with Type.isSealed and <:< java.lang.Enum") {
      import TypesFixtures.testJvmEnum

      test("for a Java enum and other types") {
        testJvmEnum[java.util.concurrent.TimeUnit] <==> Data.map(
          "Type.isJavaEnum" -> Data(true),
          "JVM enum class" -> Data(true)
        )
        testJvmEnum[Roundings.Value] <==> Data.map(
          "Type.isJavaEnum" -> Data(false),
          "JVM enum class" -> Data(false)
        )
      }
    }
  }
}

/** Types written inside an object have its `this` as their prefix. */
object PrefixFromInside extends Enumeration {
  type Kind = Value
  val First, Second = Value
  class Inner

  val prefixOfKind: Data = TypesFixtures.testPrefixObject[Kind]
  val prefixOfInner: Data = TypesFixtures.testPrefixObject[Inner]
  val classNameOfKindPrefix: String = TypesFixtures.testPrefixObjectClassName[Kind]
  val valuesOfKind: List[String] = TypesFixtures.testPrefixObjectEnumerationValues[Kind]
}
