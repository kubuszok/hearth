package hearth
package typed

import hearth.data.Data
import hearth.examples.typeintrospection.*

/** Macro implementation is in [[TypesFixturesImpl]] */
final class TypeIntrospectionScala3Spec extends MacroSuite {

  group("trait typed.Types") {

    group("methods: Type.symbolFullName, expected behavior on Scala 3") {
      import TypesFixtures.testSymbolFullName

      test("for opaque types, also defined at the top level of a file") {
        testSymbolFullName[Ids.UserId] <==> "hearth.examples.typeintrospection.Ids.UserId"
        testSymbolFullName[TopLevelId] <==> "hearth.examples.typeintrospection.TopLevelId"
      }

      test("for enum cases and Java enum constants") {
        testSymbolFullName[ScalaColor.Red.type] <==> "hearth.examples.typeintrospection.ScalaColor.Red"
        testSymbolFullName[ScalaColor] <==> "hearth.examples.typeintrospection.ScalaColor"
        testSymbolFullName[java.util.concurrent.TimeUnit.SECONDS.type] <==> "java.util.concurrent.TimeUnit.SECONDS"
      }

      test("for unions") {
        testSymbolFullName[Left | Right] <==> "<none>"
      }
    }

    group("methods: Type.{isClass, isCaseClass, isFinal, ...} of a wildcard type argument, on Scala 3") {
      import TypesFixtures.testKindFlagsOfTypeArguments

      test("the wildcard of List[? <: A] is not a class, even when A is a final case class") {
        testKindFlagsOfTypeArguments[List[? <: WildcardLeaf]] <==> Data.list(
          Data.map(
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
        )
      }
    }

    group("methods: Type.{unionMembers, unionOf}, expected behavior on Scala 3") {
      import TypesFixtures.{testIntersectionAndUnionMembers, testUnionOf}

      test("a union is decomposed into its members (nested ones flattened, Null kept), and rebuilt from them") {
        testIntersectionAndUnionMembers[(Left | Right) | Null] <==> Data.map(
          "Type.isIntersectionType" -> Data(false),
          "Type.intersectionMembers" -> Data("<none>"),
          "Type.intersectionOf(members) =:= A" -> Data("<none>"),
          "Type.isUnionType" -> Data(true),
          "Type.unionMembers" -> Data.list(
            Data("hearth.examples.typeintrospection.Left"),
            Data("hearth.examples.typeintrospection.Right"),
            Data("scala.Null")
          ),
          "Type.unionOf(members) =:= A" -> Data(true)
        )
      }

      test("the singleton type of a value of a union is not a union") {
        val leftOrRight: Left | Right = new Left {}
        testIntersectionAndUnionMembers[leftOrRight.type] <==> Data.map(
          "Type.isIntersectionType" -> Data(false),
          "Type.intersectionMembers" -> Data("<none>"),
          "Type.intersectionOf(members) =:= A" -> Data("<none>"),
          "Type.isUnionType" -> Data(false),
          "Type.unionMembers" -> Data("<none>"),
          "Type.unionOf(members) =:= A" -> Data("<none>")
        )
      }

      test("a union is built from types") {
        testUnionOf[Left, Right, Left | Right] <==> Data.map(
          "Type.unionOf(A, B) =:= A | B" -> Data(true),
          "Type.unionOf(A) =:= A" -> Data(true)
        )
      }
    }

    group("JVM enum classes: Type.isJavaEnum combined with Type.isSealed and <:< java.lang.Enum, on Scala 3") {
      import TypesFixtures.testJvmEnum

      test("is true for an enum extending java.lang.Enum, which is not a Java enum") {
        testJvmEnum[JvmColor] <==> Data.map(
          "Type.isJavaEnum" -> Data(false),
          "JVM enum class" -> Data(true)
        )
      }

      test("is false for its cases and for other enums") {
        testJvmEnum[JvmColor.Red.type] <==> Data.map(
          "Type.isJavaEnum" -> Data(false),
          "JVM enum class" -> Data(false)
        )
        testJvmEnum[ScalaColor] <==> Data.map(
          "Type.isJavaEnum" -> Data(false),
          "JVM enum class" -> Data(false)
        )
      }
    }
  }
}
