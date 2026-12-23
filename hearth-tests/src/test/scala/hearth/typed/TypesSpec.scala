package hearth
package typed

import hearth.data.Data

import scala.annotation.unused
import scala.annotation.nowarn
import scala.math.Ordering.Implicits.infixOrderingOps

/** Macro implementation is in [[TypesFixturesImpl]] */
final class TypesSpec extends MacroSuite {

  // The object is local to the method, so it has no path through its owner.
  private def localObjectCompanion(): Boolean = {
    object LocalHolder {
      final case class Local(i: Int)
      val companion: Any = TypesFixtures.testCompanionObjectValue[Local]
    }
    LocalHolder.companion == LocalHolder.Local
  }

  group("trait typed.Types") {

    group("type Type") {

      group("methods: Type.{simple, fqcn, plainPrint, prettyPrint}, expected behavior") {
        import TypesFixtures.testNamesPrinters

        test("Type.shortName of a refined type is the name of the type it refines") {
          import TypesFixtures.testShortName
          testShortName[examples.refined.WithTypeMember { type T = String }] <==> "WithTypeMember"
          testShortName[examples.refined.WithTypeMember.Aux[Int]] <==> "WithTypeMember"
        }

        test("for refined types, with their members as declared in sources") {
          def refined(members: String*): Data = refinedOf("WithTypeMember", members*)
          def refinedOf(parent: String, members: String*): Data = {
            val printed = s"hearth.examples.refined.$parent {\n${members.map(m => s"  $m\n").mkString}}"
            Data.map(
              "Type.shortName" -> Data(parent),
              "Type.fqcn" -> Data(s"hearth.examples.refined.$parent"),
              "Type.plainPrint" -> Data(printed),
              "Type.prettyPrint" -> Data(printed)
            )
          }
          testNamesPrinters[examples.refined.WithTypeMember { type T = String }] <==> refined(
            "type T = java.lang.String"
          )
          testNamesPrinters[examples.refined.WithTypeMember.Aux[Int]] <==> refined("type T = scala.Int")
          testNamesPrinters[examples.refined.WithTypeMember { type T <: AnyVal }] <==> refined("type T <: scala.AnyVal")
          testNamesPrinters[examples.refined.WithTypeMember { type T >: Int <: AnyVal }] <==> refined(
            "type T >: scala.Int <: scala.AnyVal"
          )
          testNamesPrinters[
            examples.refined.WithMembers {
              type T = Int
              def pick[B <: AnyVal](b: B, i: Int): List[B]
              def size: Int
              val label: String
            }
          ] <==> refinedOf(
            "WithMembers",
            "type T = scala.Int",
            "def pick[B <: scala.AnyVal](b: B, i: scala.Int): scala.collection.immutable.List[B]",
            "def size: scala.Int",
            "val label: java.lang.String"
          )
          testNamesPrinters[Option[examples.refined.WithTypeMember { type T = String }]] <==> Data.map(
            "Type.shortName" -> Data("Option"),
            "Type.fqcn" -> Data("scala.Option"),
            "Type.plainPrint" -> Data(
              "scala.Option[hearth.examples.refined.WithTypeMember {\n  type T = java.lang.String\n}]"
            ),
            "Type.prettyPrint" -> Data(
              "scala.Option[hearth.examples.refined.WithTypeMember {\n  type T = java.lang.String\n}]"
            )
          )
        }

        test("for primitive types") {
          List(
            testNamesPrinters[Boolean] -> "Boolean",
            testNamesPrinters[Byte] -> "Byte",
            testNamesPrinters[Short] -> "Short",
            testNamesPrinters[Int] -> "Int",
            testNamesPrinters[Long] -> "Long",
            testNamesPrinters[Float] -> "Float",
            testNamesPrinters[Double] -> "Double",
            testNamesPrinters[Char] -> "Char"
          ).foreach { case (actual, expected) =>
            actual <==> Data.map(
              "Type.shortName" -> Data(expected),
              "Type.fqcn" -> Data(s"scala.$expected"),
              "Type.plainPrint" -> Data(s"scala.$expected"),
              "Type.prettyPrint" -> Data(s"scala.$expected")
            )
          }
        }

        test("for built-in types") {
          testNamesPrinters[Unit] <==> Data.map(
            "Type.shortName" -> Data("Unit"),
            "Type.fqcn" -> Data(s"scala.Unit"),
            "Type.plainPrint" -> Data(s"scala.Unit"),
            "Type.prettyPrint" -> Data(s"scala.Unit")
          )
          testNamesPrinters[String] <==> Data.map(
            "Type.shortName" -> Data("String"),
            "Type.fqcn" -> Data("java.lang.String"),
            "Type.plainPrint" -> Data("java.lang.String"),
            "Type.prettyPrint" -> Data("java.lang.String")
          )
          testNamesPrinters[Array[Int]] <==> Data.map(
            "Type.shortName" -> Data("Array"),
            "Type.fqcn" -> Data("scala.Array"),
            "Type.plainPrint" -> Data("scala.Array[scala.Int]"),
            "Type.prettyPrint" -> Data("scala.Array[scala.Int]")
          )
        }

        test("for type-system-special types") {
          testNamesPrinters[Any] <==> Data.map(
            "Type.shortName" -> Data("Any"),
            "Type.fqcn" -> Data("scala.Any"),
            "Type.plainPrint" -> Data("scala.Any"),
            "Type.prettyPrint" -> Data("scala.Any")
          )
          testNamesPrinters[AnyRef] <==> Data.map(
            "Type.shortName" -> Data("Object"),
            "Type.fqcn" -> Data("java.lang.Object"),
            "Type.plainPrint" -> Data("java.lang.Object"),
            "Type.prettyPrint" -> Data("java.lang.Object")
          )
          testNamesPrinters[AnyVal] <==> Data.map(
            "Type.shortName" -> Data("AnyVal"),
            "Type.fqcn" -> Data("scala.AnyVal"),
            "Type.plainPrint" -> Data("scala.AnyVal"),
            "Type.prettyPrint" -> Data("scala.AnyVal")
          )
          testNamesPrinters[Null] <==> Data.map(
            "Type.shortName" -> Data("Null"),
            "Type.fqcn" -> Data("scala.Null"),
            "Type.plainPrint" -> Data("scala.Null"),
            "Type.prettyPrint" -> Data("scala.Null")
          )
          testNamesPrinters[Nothing] <==> Data.map(
            "Type.shortName" -> Data("Nothing"),
            "Type.fqcn" -> Data("scala.Nothing"),
            "Type.plainPrint" -> Data("scala.Nothing"),
            "Type.prettyPrint" -> Data("scala.Nothing")
          )
        }

        // Pins the current behavior for wildcard (Scala 3) / existential (Scala 2) type arguments.
        test("for wildcard type arguments (pinned current behavior)") {
          testNamesPrinters[List[?]] <==> Data.map(
            "Type.shortName" -> Data("List"),
            "Type.fqcn" -> Data("scala.collection.immutable.List"),
            // Scala 3 keeps the wildcard as explicit type bounds, while on Scala 2 the wildcard passed as
            // a type argument is absorbed into its upper bound (Any) by the time the macro sees it.
            "Type.plainPrint" -> Data(
              if (LanguageVersion.byHearth.isScala3) "scala.collection.immutable.List[_ >: scala.Nothing <: scala.Any]"
              else "scala.collection.immutable.List[scala.Any]"
            ),
            "Type.prettyPrint" -> Data(
              if (LanguageVersion.byHearth.isScala3) "scala.collection.immutable.List[_ >: scala.Nothing <: scala.Any]"
              else "scala.collection.immutable.List[scala.Any]"
            )
          )
        }

        test("for top-level classes (non-sealed)") {
          List(
            testNamesPrinters[examples.classes.ExampleTrait] -> (("ExampleTrait", "")),
            testNamesPrinters[examples.classes.ExampleTraitWithTypeParam[Int]] -> ((
              "ExampleTraitWithTypeParam",
              "[scala.Int]"
            )),
            testNamesPrinters[examples.classes.ExampleAbstractClass] -> (("ExampleAbstractClass", "")),
            testNamesPrinters[examples.classes.ExampleAbstractClassWithTypeParam[Int]] -> ((
              "ExampleAbstractClassWithTypeParam",
              "[scala.Int]"
            )),
            testNamesPrinters[examples.classes.ExampleClass] -> (("ExampleClass", "")),
            testNamesPrinters[examples.classes.ExampleClassWithTypeParam[Int]] -> ((
              "ExampleClassWithTypeParam",
              "[scala.Int]"
            )),
            testNamesPrinters[examples.classes.ExampleCaseClass] -> (("ExampleCaseClass", "")),
            testNamesPrinters[examples.classes.ExampleCaseClassWithTypeParam[Int]] -> ((
              "ExampleCaseClassWithTypeParam",
              "[scala.Int]"
            ))
          ).foreach { case (actual, (expected, params)) =>
            actual <==> Data.map(
              "Type.shortName" -> Data(expected),
              "Type.fqcn" -> Data(s"hearth.examples.classes.$expected"),
              "Type.plainPrint" -> Data(s"hearth.examples.classes.$expected$params"),
              "Type.prettyPrint" -> Data(s"hearth.examples.classes.$expected$params")
            )
          }
        }

        test("for inner classes (non-sealed)") {
          @unused @nowarn
          trait ExampleTrait
          @unused @nowarn
          trait ExampleTraitWithTypeParam[A]

          @unused @nowarn
          abstract class ExampleAbstractClass
          @unused @nowarn
          abstract class ExampleAbstractClassWithTypeParam[A]

          @unused @nowarn
          final class ExampleClass
          @unused @nowarn
          final class ExampleClassWithTypeParam[A]

          @unused @nowarn
          case class ExampleCaseClass(a: Int)
          @unused @nowarn
          case class ExampleCaseClassWithTypeParam[A](a: A)

          List(
            testNamesPrinters[ExampleTrait] -> (("ExampleTrait", "")),
            testNamesPrinters[ExampleTraitWithTypeParam[Int]] -> (("ExampleTraitWithTypeParam", "[scala.Int]")),
            testNamesPrinters[ExampleAbstractClass] -> (("ExampleAbstractClass", "")),
            testNamesPrinters[ExampleAbstractClassWithTypeParam[Int]] -> ((
              "ExampleAbstractClassWithTypeParam",
              "[scala.Int]"
            )),
            testNamesPrinters[ExampleClass] -> (("ExampleClass", "")),
            testNamesPrinters[ExampleClassWithTypeParam[Int]] -> (("ExampleClassWithTypeParam", "[scala.Int]")),
            testNamesPrinters[ExampleCaseClass] -> (("ExampleCaseClass", "")),
            testNamesPrinters[ExampleCaseClassWithTypeParam[Int]] -> (("ExampleCaseClassWithTypeParam", "[scala.Int]"))
          ).foreach { case (actual, (expected, params)) =>
            actual <==> Data.map(
              "Type.shortName" -> Data(expected),
              "Type.fqcn" -> Data(s"hearth.typed.TypesSpec.$expected"),
              "Type.plainPrint" -> Data(s"hearth.typed.TypesSpec.$expected$params"),
              "Type.prettyPrint" -> Data(s"hearth.typed.TypesSpec.$expected$params")
            )
          }
        }

        test("for enumerations") {
          List(
            testNamesPrinters[examples.enums.WeekDay.type] -> ((
              "WeekDay",
              "WeekDay.type",
              ""
            )),
            testNamesPrinters[examples.enums.WeekDay.Value] -> ((
              "Value",
              "WeekDay.Value",
              ""
            )),
            testNamesPrinters[examples.enums.Planet.type] -> ((
              "Planet",
              "Planet.type",
              ""
            )),
            testNamesPrinters[examples.enums.Planet.Value] -> (("Value", "Planet.Value", "")),
            testNamesPrinters[examples.enums.ExampleSealedTrait] -> (("ExampleSealedTrait", "ExampleSealedTrait", "")),
            testNamesPrinters[examples.enums.ExampleSealedTraitWithTypeParam[Int]] -> ((
              "ExampleSealedTraitWithTypeParam",
              "ExampleSealedTraitWithTypeParam",
              "[scala.Int]"
            )),
            testNamesPrinters[examples.enums.ExampleSealedTraitGADT[Unit]] -> ((
              "ExampleSealedTraitGADT",
              "ExampleSealedTraitGADT",
              "[scala.Unit]"
            ))
          ).foreach { case (actual, (shortName, longName, params)) =>
            actual <==> Data.map(
              "Type.shortName" -> Data(shortName),
              "Type.fqcn" -> Data(s"hearth.examples.enums.$longName"),
              "Type.plainPrint" -> Data(s"hearth.examples.enums.$longName$params"),
              "Type.prettyPrint" -> Data(s"hearth.examples.enums.$longName$params")
            )
          }
        }

        test("for enumeration value singletons") {
          // Singleton types of Enumeration vals should use the val name, not "Value"
          List(
            testNamesPrinters[examples.enums.WeekDay.Mon.type] -> ((
              "Mon",
              "WeekDay.Mon.type"
            )),
            testNamesPrinters[examples.enums.WeekDay.Tue.type] -> ((
              "Tue",
              "WeekDay.Tue.type"
            ))
          ).foreach { case (actual, (shortName, longName)) =>
            actual <==> Data.map(
              "Type.shortName" -> Data(shortName),
              "Type.fqcn" -> Data(s"hearth.examples.enums.$longName"),
              "Type.plainPrint" -> Data(s"hearth.examples.enums.$longName"),
              "Type.prettyPrint" -> Data(s"hearth.examples.enums.$longName")
            )
          }
        }

        test("for enumeration children (shortName via directChildren)") {
          import TypesFixtures.testChildrenNames

          // Tests shortName for children types as produced by directChildren (the actual derivation workflow)
          testChildrenNames[examples.enums.WeekDay.Value] <==> Data.map(
            "Fri" -> Data("Fri"),
            "Mon" -> Data("Mon"),
            "Sat" -> Data("Sat"),
            "Sun" -> Data("Sun"),
            "Thu" -> Data("Thu"),
            "Tue" -> Data("Tue"),
            "Wed" -> Data("Wed")
          )
        }
      }

      group("methods: Type.{classOfType} expected behavior") {
        import TypesFixtures.testClassOfType

        test("for primitive types") {
          testClassOfType[Boolean] <==> Data.map("Type.classOfType" -> Data(classOf[Boolean].toString))
          testClassOfType[Byte] <==> Data.map("Type.classOfType" -> Data(classOf[Byte].toString))
          testClassOfType[Short] <==> Data.map("Type.classOfType" -> Data(classOf[Short].toString))
          testClassOfType[Int] <==> Data.map("Type.classOfType" -> Data(classOf[Int].toString))
          testClassOfType[Long] <==> Data.map("Type.classOfType" -> Data(classOf[Long].toString))
          testClassOfType[Float] <==> Data.map("Type.classOfType" -> Data(classOf[Float].toString))
          testClassOfType[Double] <==> Data.map("Type.classOfType" -> Data(classOf[Double].toString))
          testClassOfType[Char] <==> Data.map("Type.classOfType" -> Data(classOf[Char].toString))
        }

        test("for built-in types".tag(Tags.platformMismatch)) {
          testClassOfType[Unit] <==> Data.map("Type.classOfType" -> Data(classOf[Unit].toString))
          testClassOfType[String] <==> Data.map("Type.classOfType" -> Data(classOf[String].toString))
          if (!Platform.byHearth.isNative) {
            // FIXME:
            // On Native we have:
            //   classOf[Array[Int]].toString == "class scala.scalanative.runtime.IntArray"
            // instead of:
            //   classOf[Array[Int]].toString == "class [I"
            // we might need to fix it or report misalignment in behavior (Scala.js simulate JVM behavior).
            testClassOfType[Array[Int]] <==> Data.map("Type.classOfType" -> Data(classOf[Array[Int]].toString))
          }
        }

        test("for a symbolic (JVM-encoded) class name") {
          // Candidates derived from the (decoded) printed name are not enough: for a symbolic name like `::` that
          // gives `scala.collection.immutable.::`, which `Class.forName` never resolves, so the JVM-encoded
          // `scala.collection.immutable.$colon$colon` is needed. (JVM-only: the assertion compares the macro-time
          // class - always resolved on the compiler's JVM - against the JVM runtime class.)
          if (Platform.byHearth.isJvm) {
            testClassOfType[::[Int]] <==> Data.map("Type.classOfType" -> Data(classOf[::[Int]].toString))
          }
        }

        test("for type-system-special types") {
          testClassOfType[Any] <==> Data.map("Type.classOfType" -> Data(classOf[Any].toString))
          testClassOfType[AnyRef] <==> Data.map("Type.classOfType" -> Data(classOf[AnyRef].toString))
          testClassOfType[AnyVal] <==> Data.map("Type.classOfType" -> Data(classOf[AnyVal].toString))
          testClassOfType[Null] <==> Data.map("Type.classOfType" -> Data(classOf[Null].toString))
          testClassOfType[Nothing] <==> Data.map("Type.classOfType" -> Data(classOf[Nothing].toString))
        }

        test("for top-level classes (non-sealed)") {
          testClassOfType[examples.classes.ExampleTrait] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.classes.ExampleTrait].toString)
          )
          testClassOfType[examples.classes.ExampleTraitWithTypeParam[Int]] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.classes.ExampleTraitWithTypeParam[Int]].toString)
          )
          testClassOfType[examples.classes.ExampleAbstractClass] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.classes.ExampleAbstractClass].toString)
          )
          testClassOfType[examples.classes.ExampleAbstractClassWithTypeParam[Int]] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.classes.ExampleAbstractClassWithTypeParam[Int]].toString)
          )
          testClassOfType[examples.classes.ExampleClass] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.classes.ExampleClass].toString)
          )
          testClassOfType[examples.classes.ExampleClassWithTypeParam[Int]] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.classes.ExampleClassWithTypeParam[Int]].toString)
          )
          testClassOfType[examples.classes.ExampleCaseClass] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.classes.ExampleCaseClass].toString)
          )
          testClassOfType[examples.classes.ExampleCaseClassWithTypeParam[Int]] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.classes.ExampleCaseClassWithTypeParam[Int]].toString)
          )
        }

        test(
          "for inner classes (non-sealed) should not work, since Classes are not available in the macro classpath yet"
        ) {
          @unused @nowarn
          trait ExampleTrait
          @unused @nowarn
          trait ExampleTraitWithTypeParam[A]

          @unused @nowarn
          abstract class ExampleAbstractClass
          @unused @nowarn
          abstract class ExampleAbstractClassWithTypeParam[A]

          @unused @nowarn
          final class ExampleClass
          @unused @nowarn
          final class ExampleClassWithTypeParam[A]

          @unused @nowarn
          case class ExampleCaseClass(a: Int)
          @unused @nowarn
          case class ExampleCaseClassWithTypeParam[A](a: A)

          testClassOfType[ExampleTrait] <==> Data.map("Type.classOfType" -> Data("not on classpath"))
          testClassOfType[ExampleTraitWithTypeParam[Int]] <==> Data.map("Type.classOfType" -> Data("not on classpath"))
          testClassOfType[ExampleAbstractClass] <==> Data.map("Type.classOfType" -> Data("not on classpath"))
          testClassOfType[ExampleAbstractClassWithTypeParam[Int]] <==> Data.map(
            "Type.classOfType" -> Data("not on classpath")
          )
          testClassOfType[ExampleClass] <==> Data.map("Type.classOfType" -> Data("not on classpath"))
          testClassOfType[ExampleClassWithTypeParam[Int]] <==> Data.map("Type.classOfType" -> Data("not on classpath"))
          testClassOfType[ExampleCaseClass] <==> Data.map("Type.classOfType" -> Data("not on classpath"))
          testClassOfType[ExampleCaseClassWithTypeParam[Int]] <==> Data.map(
            "Type.classOfType" -> Data("not on classpath")
          )
        }

        test("for enumerations") {
          testClassOfType[examples.enums.WeekDay.type] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.enums.WeekDay.type].toString)
          )
          // FIXME:
          // In the runtime `examples.enums.WeekDay.Value` will be `scala.Eumeration$Value`
          // so we have to come up with a fallback that resolves a different name for the type.
          // testClassOfType[examples.enums.WeekDay.Value] <==> Data(
          //   Map("Type.classOfType" -> Data(classOf[examples.enums.WeekDay.Value].toString))
          // )
          testClassOfType[examples.enums.Planet.type] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.enums.Planet.type].toString)
          )
          // FIXME:
          // In the runtime `examples.enums.WeekDay.Value` will be `scala.Eumeration$Value`
          // so we have to come up with a fallback that resolves a different name for the type.
          // testClassOfType[examples.enums.Planet.Value] <==> Data(
          //   Map("Type.classOfType" -> Data(classOf[examples.enums.Planet.Value].toString))
          // )
          testClassOfType[examples.enums.ExampleSealedTrait] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.enums.ExampleSealedTrait].toString)
          )
          testClassOfType[examples.enums.ExampleSealedTraitWithTypeParam[Int]] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.enums.ExampleSealedTraitWithTypeParam[Int]].toString)
          )
          testClassOfType[examples.enums.ExampleSealedTraitGADT[Unit]] <==> Data.map(
            "Type.classOfType" -> Data(classOf[examples.enums.ExampleSealedTraitGADT[Unit]].toString)
          )
        }
      }

      group("methods: Type.{position} expected behavior") {
        import TypesFixtures.testPosition
        // Apparently: Scala 2 does not store position for for types from previous compilation unit,
        // Scala 3 does store... something? Filename?
        val isScala3 = LanguageVersion.byHearth.isScala3
        val isScala3_8plus = isScala3 && ScalaVersion.byCompileTime >= ScalaVersion(3, 8, 0)
        val isPositionTrimmed =
          testPosition[examples.classes.ExampleTrait] == Data.map("Type.position" -> Data("classes.scala:1:1"))
        def classPosition(line: Int, column: Int): String =
          if (!isScala3) "<no position>"
          else if (isPositionTrimmed) "classes.scala:1:1"
          else s"classes.scala:$line:$column"
        def enumPosition(line: Int, column: Int): String =
          if (!isScala3) "<no position>" else if (isPositionTrimmed) "enums.scala:1:1" else s"enums.scala:$line:$column"

        test("for primitive types") {
          testPosition[Boolean] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "Boolean.scala:1:1" else "<no position>")
          )
          testPosition[Byte] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "Byte.scala:1:1" else "<no position>")
          )
          testPosition[Short] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "Short.scala:1:1" else "<no position>")
          )
          testPosition[Int] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "Int.scala:1:1" else "<no position>")
          )
          testPosition[Long] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "Long.scala:1:1" else "<no position>")
          )
          testPosition[Float] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "Float.scala:1:1" else "<no position>")
          )
          testPosition[Double] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "Double.scala:1:1" else "<no position>")
          )
          testPosition[Char] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "Char.scala:1:1" else "<no position>")
          )
        }

        test("for built-in types".tag(Tags.langVerMismatch)) {
          testPosition[Unit] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "Unit.scala:1:1" else "<no position>")
          )
          testPosition[String] <==> Data.map(
            "Type.position" -> Data(if (isScala3) "Predef.scala:1:1" else "<no position>")
          )
          testPosition[Array[Int]] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "Array.scala:1:1" else "<no position>")
          )
        }

        test("for type-system-special types".tag(Tags.langVerMismatch)) {
          testPosition[Any] <==> Data.map("Type.position" -> Data("<no position>"))
          testPosition[AnyRef] <==> Data.map("Type.position" -> Data("<no position>"))
          testPosition[AnyVal] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "AnyVal.scala:1:1" else "<no position>")
          )
          testPosition[Null] <==> Data.map("Type.position" -> Data("<no position>"))
          testPosition[Nothing] <==> Data.map("Type.position" -> Data("<no position>"))
        }

        test("for top-level classes (non-sealed)".tag(Tags.langVerMismatch)) {
          testPosition[examples.classes.ExampleTrait] <==> Data.map(
            "Type.position" -> Data(classPosition(5, 7))
          )
          testPosition[examples.classes.ExampleTraitWithTypeParam[Int]] <==> Data.map(
            "Type.position" -> Data(classPosition(6, 7))
          )
          testPosition[examples.classes.ExampleAbstractClass] <==> Data.map(
            "Type.position" -> Data(classPosition(8, 16))
          )
          testPosition[examples.classes.ExampleAbstractClassWithTypeParam[Int]] <==> Data.map(
            "Type.position" -> Data(classPosition(9, 16))
          )
          testPosition[examples.classes.ExampleClass] <==> Data.map(
            "Type.position" -> Data(classPosition(11, 13))
          )
          testPosition[examples.classes.ExampleClassWithTypeParam[Int]] <==> Data.map(
            "Type.position" -> Data(classPosition(12, 13))
          )
          testPosition[examples.classes.ExampleCaseClass] <==> Data.map(
            "Type.position" -> Data(classPosition(14, 12))
          )
          testPosition[examples.classes.ExampleCaseClassWithTypeParam[Int]] <==> Data.map(
            "Type.position" -> Data(classPosition(15, 12))
          )
        }

        test(
          "for inner classes (non-sealed) should not work, since Classes are not available in the macro classpath yet"
        ) {
          val firstTestLine = implicitly[munit.Location].line

          @unused @nowarn
          trait ExampleTrait
          @unused @nowarn
          trait ExampleTraitWithTypeParam[A]

          @unused @nowarn
          abstract class ExampleAbstractClass
          @unused @nowarn
          abstract class ExampleAbstractClassWithTypeParam[A]

          @unused @nowarn
          final class ExampleClass
          @unused @nowarn
          final class ExampleClassWithTypeParam[A]

          @unused @nowarn
          case class ExampleCaseClass(a: Int)
          @unused @nowarn
          case class ExampleCaseClassWithTypeParam[A](a: A)

          testPosition[ExampleTrait] <==> Data.map("Type.position" -> Data(s"TypesSpec.scala:${firstTestLine + 3}:17"))
          testPosition[ExampleTraitWithTypeParam[Int]] <==> Data.map(
            "Type.position" -> Data(s"TypesSpec.scala:${firstTestLine + 5}:17")
          )
          testPosition[ExampleAbstractClass] <==> Data.map(
            "Type.position" -> Data(s"TypesSpec.scala:${firstTestLine + 8}:26")
          )
          testPosition[ExampleAbstractClassWithTypeParam[Int]] <==> Data.map(
            "Type.position" -> Data(s"TypesSpec.scala:${firstTestLine + 10}:26")
          )
          testPosition[ExampleClass] <==> Data.map("Type.position" -> Data(s"TypesSpec.scala:${firstTestLine + 13}:23"))
          testPosition[ExampleClassWithTypeParam[Int]] <==> Data.map(
            "Type.position" -> Data(s"TypesSpec.scala:${firstTestLine + 15}:23")
          )
          testPosition[ExampleCaseClass] <==> Data.map(
            "Type.position" -> Data(s"TypesSpec.scala:${firstTestLine + 18}:22")
          )
          testPosition[ExampleCaseClassWithTypeParam[Int]] <==> Data.map(
            "Type.position" -> Data(s"TypesSpec.scala:${firstTestLine + 20}:22")
          )
        }

        test("for enumerations".tag(Tags.langVerMismatch)) {
          // Apparently: Scala 2 does not store position for for types from previous compilation unit,
          // Scala 3 does store... something? Filename?
          testPosition[examples.enums.WeekDay.type] <==> Data.map(
            "Type.position" -> Data(enumPosition(5, 8))
          )
          testPosition[examples.enums.WeekDay.Value] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "Enumeration.scala:1:1" else "<no position>")
          )
          testPosition[examples.enums.Planet.type] <==> Data.map(
            "Type.position" -> Data(enumPosition(10, 8))
          )
          testPosition[examples.enums.Planet.Value] <==> Data.map(
            "Type.position" -> Data(if (isScala3_8plus) "Enumeration.scala:1:1" else "<no position>")
          )
          testPosition[examples.enums.ExampleSealedTrait] <==> Data.map(
            "Type.position" -> Data(enumPosition(32, 14))
          )
          testPosition[examples.enums.ExampleSealedTraitWithTypeParam[Int]] <==> Data.map(
            "Type.position" -> Data(enumPosition(38, 14))
          )
          testPosition[examples.enums.ExampleSealedTraitGADT[Unit]] <==> Data.map(
            "Type.position" -> Data(enumPosition(44, 14))
          )
        }
      }

      group("methods: Type.{directChildren, exhaustiveChildren} expected behavior") {
        import TypesFixtures.testChildren

        test("for primitive types") {
          List(
            testChildren[Boolean],
            testChildren[Byte],
            testChildren[Short],
            testChildren[Int],
            testChildren[Long],
            testChildren[Float],
            testChildren[Double],
            testChildren[Char]
          ).foreach {
            _ <==> Data.map(
              "Type.directChildren" -> Data("<no direct children>"),
              "Type.exhaustiveChildren" -> Data("<no exhaustive children>")
            )
          }
        }

        test("for built-in types") {
          List(
            testChildren[Unit],
            testChildren[String],
            testChildren[Array[Int]]
          ).foreach {
            _ <==> Data.map(
              "Type.directChildren" -> Data("<no direct children>"),
              "Type.exhaustiveChildren" -> Data("<no exhaustive children>")
            )
          }
        }

        test("for type-system-special types") {
          List(
            testChildren[Any],
            testChildren[AnyRef],
            testChildren[AnyVal],
            testChildren[Null],
            testChildren[Nothing]
          ).foreach {
            _ <==> Data.map(
              "Type.directChildren" -> Data("<no direct children>"),
              "Type.exhaustiveChildren" -> Data("<no exhaustive children>")
            )
          }
        }

        test("for top-level classes (non-sealed)") {
          List(
            testChildren[examples.classes.ExampleTrait],
            testChildren[examples.classes.ExampleTraitWithTypeParam[Int]],
            testChildren[examples.classes.ExampleAbstractClass],
            testChildren[examples.classes.ExampleAbstractClassWithTypeParam[Int]],
            testChildren[examples.classes.ExampleClass],
            testChildren[examples.classes.ExampleClassWithTypeParam[Int]],
            testChildren[examples.classes.ExampleCaseClass],
            testChildren[examples.classes.ExampleCaseClassWithTypeParam[Int]]
          ).foreach {
            _ <==> Data.map(
              "Type.directChildren" -> Data("<no direct children>"),
              "Type.exhaustiveChildren" -> Data("<no exhaustive children>")
            )
          }
        }

        test("for inner classes (non-sealed)") {
          @unused @nowarn
          trait ExampleTrait
          @unused @nowarn
          trait ExampleTraitWithTypeParam[A]

          @unused @nowarn
          abstract class ExampleAbstractClass
          @unused @nowarn
          abstract class ExampleAbstractClassWithTypeParam[A]

          @unused @nowarn
          final class ExampleClass
          @unused @nowarn
          final class ExampleClassWithTypeParam[A]

          @unused @nowarn
          case class ExampleCaseClass(a: Int)
          @unused @nowarn
          case class ExampleCaseClassWithTypeParam[A](a: A)

          List(
            testChildren[ExampleTrait],
            testChildren[ExampleTraitWithTypeParam[Int]],
            testChildren[ExampleAbstractClass],
            testChildren[ExampleAbstractClassWithTypeParam[Int]],
            testChildren[ExampleClass],
            testChildren[ExampleClassWithTypeParam[Int]],
            testChildren[ExampleCaseClass],
            testChildren[ExampleCaseClassWithTypeParam[Int]]
          ).foreach {
            _ <==> Data.map(
              "Type.directChildren" -> Data("<no direct children>"),
              "Type.exhaustiveChildren" -> Data("<no exhaustive children>")
            )
          }
        }

        test("for enumerations") {
          testChildren[examples.enums.WeekDay.type] <==> Data.map(
            "Type.directChildren" -> Data.map(
              "Fri" -> Data("hearth.examples.enums.WeekDay.Fri.type"),
              "Mon" -> Data("hearth.examples.enums.WeekDay.Mon.type"),
              "Sat" -> Data("hearth.examples.enums.WeekDay.Sat.type"),
              "Sun" -> Data("hearth.examples.enums.WeekDay.Sun.type"),
              "Thu" -> Data("hearth.examples.enums.WeekDay.Thu.type"),
              "Tue" -> Data("hearth.examples.enums.WeekDay.Tue.type"),
              "Wed" -> Data("hearth.examples.enums.WeekDay.Wed.type")
            ),
            "Type.exhaustiveChildren" -> Data.map(
              "Fri" -> Data("hearth.examples.enums.WeekDay.Fri.type"),
              "Mon" -> Data("hearth.examples.enums.WeekDay.Mon.type"),
              "Sat" -> Data("hearth.examples.enums.WeekDay.Sat.type"),
              "Sun" -> Data("hearth.examples.enums.WeekDay.Sun.type"),
              "Thu" -> Data("hearth.examples.enums.WeekDay.Thu.type"),
              "Tue" -> Data("hearth.examples.enums.WeekDay.Tue.type"),
              "Wed" -> Data("hearth.examples.enums.WeekDay.Wed.type")
            )
          )
          testChildren[examples.enums.WeekDay.Value] <==> Data.map(
            "Type.directChildren" -> Data.map(
              "Fri" -> Data("hearth.examples.enums.WeekDay.Fri.type"),
              "Mon" -> Data("hearth.examples.enums.WeekDay.Mon.type"),
              "Sat" -> Data("hearth.examples.enums.WeekDay.Sat.type"),
              "Sun" -> Data("hearth.examples.enums.WeekDay.Sun.type"),
              "Thu" -> Data("hearth.examples.enums.WeekDay.Thu.type"),
              "Tue" -> Data("hearth.examples.enums.WeekDay.Tue.type"),
              "Wed" -> Data("hearth.examples.enums.WeekDay.Wed.type")
            ),
            "Type.exhaustiveChildren" -> Data.map(
              "Fri" -> Data("hearth.examples.enums.WeekDay.Fri.type"),
              "Mon" -> Data("hearth.examples.enums.WeekDay.Mon.type"),
              "Sat" -> Data("hearth.examples.enums.WeekDay.Sat.type"),
              "Sun" -> Data("hearth.examples.enums.WeekDay.Sun.type"),
              "Thu" -> Data("hearth.examples.enums.WeekDay.Thu.type"),
              "Tue" -> Data("hearth.examples.enums.WeekDay.Tue.type"),
              "Wed" -> Data("hearth.examples.enums.WeekDay.Wed.type")
            )
          )
          testChildren[examples.enums.Planet.type] <==> Data.map(
            "Type.directChildren" -> Data.map(
              "Earth" -> Data("hearth.examples.enums.Planet.Earth.type"),
              "Jupiter" -> Data("hearth.examples.enums.Planet.Jupiter.type"),
              "Mars" -> Data("hearth.examples.enums.Planet.Mars.type"),
              "Mercury" -> Data("hearth.examples.enums.Planet.Mercury.type"),
              "Neptune" -> Data("hearth.examples.enums.Planet.Neptune.type"),
              "Saturn" -> Data("hearth.examples.enums.Planet.Saturn.type"),
              "Uranus" -> Data("hearth.examples.enums.Planet.Uranus.type"),
              "Venus" -> Data("hearth.examples.enums.Planet.Venus.type")
            ),
            "Type.exhaustiveChildren" -> Data.map(
              "Earth" -> Data("hearth.examples.enums.Planet.Earth.type"),
              "Jupiter" -> Data("hearth.examples.enums.Planet.Jupiter.type"),
              "Mars" -> Data("hearth.examples.enums.Planet.Mars.type"),
              "Mercury" -> Data("hearth.examples.enums.Planet.Mercury.type"),
              "Neptune" -> Data("hearth.examples.enums.Planet.Neptune.type"),
              "Saturn" -> Data("hearth.examples.enums.Planet.Saturn.type"),
              "Uranus" -> Data("hearth.examples.enums.Planet.Uranus.type"),
              "Venus" -> Data("hearth.examples.enums.Planet.Venus.type")
            )
          )
          testChildren[examples.enums.Planet.Value] <==> Data.map(
            "Type.directChildren" -> Data.map(
              "Earth" -> Data("hearth.examples.enums.Planet.Earth.type"),
              "Jupiter" -> Data("hearth.examples.enums.Planet.Jupiter.type"),
              "Mars" -> Data("hearth.examples.enums.Planet.Mars.type"),
              "Mercury" -> Data("hearth.examples.enums.Planet.Mercury.type"),
              "Neptune" -> Data("hearth.examples.enums.Planet.Neptune.type"),
              "Saturn" -> Data("hearth.examples.enums.Planet.Saturn.type"),
              "Uranus" -> Data("hearth.examples.enums.Planet.Uranus.type"),
              "Venus" -> Data("hearth.examples.enums.Planet.Venus.type")
            ),
            "Type.exhaustiveChildren" -> Data.map(
              "Earth" -> Data("hearth.examples.enums.Planet.Earth.type"),
              "Jupiter" -> Data("hearth.examples.enums.Planet.Jupiter.type"),
              "Mars" -> Data("hearth.examples.enums.Planet.Mars.type"),
              "Mercury" -> Data("hearth.examples.enums.Planet.Mercury.type"),
              "Neptune" -> Data("hearth.examples.enums.Planet.Neptune.type"),
              "Saturn" -> Data("hearth.examples.enums.Planet.Saturn.type"),
              "Uranus" -> Data("hearth.examples.enums.Planet.Uranus.type"),
              "Venus" -> Data("hearth.examples.enums.Planet.Venus.type")
            )
          )
          testChildren[examples.enums.ExampleSealedTrait] <==> Data.map(
            "Type.directChildren" -> Data.map(
              "ExampleSealedTraitClass" -> Data("hearth.examples.enums.ExampleSealedTrait.ExampleSealedTraitClass"),
              "ExampleSealedTraitObject" -> Data(
                "hearth.examples.enums.ExampleSealedTrait.ExampleSealedTraitObject.type"
              )
            ),
            "Type.exhaustiveChildren" -> Data.map(
              "ExampleSealedTraitClass" -> Data("hearth.examples.enums.ExampleSealedTrait.ExampleSealedTraitClass"),
              "ExampleSealedTraitObject" -> Data(
                "hearth.examples.enums.ExampleSealedTrait.ExampleSealedTraitObject.type"
              )
            )
          )
          testChildren[examples.enums.ExampleSealedTraitWithTypeParam[Int]] <==> Data.map(
            "Type.directChildren" -> Data.map(
              "ExampleSealedTraitWithTypeParamClass" -> Data(
                "hearth.examples.enums.ExampleSealedTraitWithTypeParam.ExampleSealedTraitWithTypeParamClass[scala.Int]"
              ),
              "ExampleSealedTraitWithTypeParamObject" -> Data(
                "hearth.examples.enums.ExampleSealedTraitWithTypeParam.ExampleSealedTraitWithTypeParamObject.type"
              )
            ),
            "Type.exhaustiveChildren" -> Data.map(
              "ExampleSealedTraitWithTypeParamClass" -> Data(
                "hearth.examples.enums.ExampleSealedTraitWithTypeParam.ExampleSealedTraitWithTypeParamClass[scala.Int]"
              ),
              "ExampleSealedTraitWithTypeParamObject" -> Data(
                "hearth.examples.enums.ExampleSealedTraitWithTypeParam.ExampleSealedTraitWithTypeParamObject.type"
              )
            )
          )
          // Alias with fewer/reordered type arguments than the sealed trait
          testChildren[examples.enums.ExampleSealedTraitPhantom.Partial[Int]] <==> Data.map(
            "Type.directChildren" -> Data.map(
              "ExampleSealedTraitPhantomClass" -> Data(
                "hearth.examples.enums.ExampleSealedTraitPhantom.ExampleSealedTraitPhantomClass[scala.Int, scala.Any]"
              ),
              "ExampleSealedTraitPhantomObject" -> Data(
                "hearth.examples.enums.ExampleSealedTraitPhantom.ExampleSealedTraitPhantomObject.type"
              )
            ),
            "Type.exhaustiveChildren" -> Data.map(
              "ExampleSealedTraitPhantomClass" -> Data(
                "hearth.examples.enums.ExampleSealedTraitPhantom.ExampleSealedTraitPhantomClass[scala.Int, scala.Any]"
              )
            )
          )
          testChildren[examples.enums.ExampleSealedTraitPhantom.Reordered[Int, Any]] <==> Data.map(
            "Type.directChildren" -> Data.map(
              "ExampleSealedTraitPhantomClass" -> Data(
                "hearth.examples.enums.ExampleSealedTraitPhantom.ExampleSealedTraitPhantomClass[scala.Int, scala.Any]"
              ),
              "ExampleSealedTraitPhantomObject" -> Data(
                "hearth.examples.enums.ExampleSealedTraitPhantom.ExampleSealedTraitPhantomObject.type"
              )
            ),
            "Type.exhaustiveChildren" -> Data.map(
              "ExampleSealedTraitPhantomClass" -> Data(
                "hearth.examples.enums.ExampleSealedTraitPhantom.ExampleSealedTraitPhantomClass[scala.Int, scala.Any]"
              )
            )
          )
          testChildren[examples.enums.ExampleSealedTraitPhantom.ReorderedPartial[Int]] <==> Data.map(
            "Type.directChildren" -> Data.map(
              "ExampleSealedTraitPhantomClass" -> Data(
                "hearth.examples.enums.ExampleSealedTraitPhantom.ExampleSealedTraitPhantomClass[scala.Int, scala.Any]"
              ),
              "ExampleSealedTraitPhantomObject" -> Data(
                "hearth.examples.enums.ExampleSealedTraitPhantom.ExampleSealedTraitPhantomObject.type"
              )
            ),
            "Type.exhaustiveChildren" -> Data.map(
              "ExampleSealedTraitPhantomClass" -> Data(
                "hearth.examples.enums.ExampleSealedTraitPhantom.ExampleSealedTraitPhantomClass[scala.Int, scala.Any]"
              )
            )
          )
          testChildren[examples.enums.ExampleSealedTraitGADT[Unit]] <==> Data.map(
            "Type.directChildren" -> Data.map(
              "ExampleSealedTraitWithTypeParamClass" -> Data(
                "hearth.examples.enums.ExampleSealedTraitGADT.ExampleSealedTraitWithTypeParamClass"
              ),
              "ExampleSealedTraitWithTypeParamObject" -> Data(
                "hearth.examples.enums.ExampleSealedTraitGADT.ExampleSealedTraitWithTypeParamObject.type"
              )
            ),
            "Type.exhaustiveChildren" -> Data.map(
              "ExampleSealedTraitWithTypeParamObject" -> Data(
                "hearth.examples.enums.ExampleSealedTraitGADT.ExampleSealedTraitWithTypeParamObject.type"
              )
            )
          )
        }
      }

      test("methods: Type.{annotations} expected behavior") {
        import TypesFixtures.testAnnotations

        test("on traits") {
          testAnnotations[examples.methods.Trait] <==> Data.map(
            "Type.annotations" -> Data.list(
              Data("hearth.examples.methods.ExampleAnnotation")
            )
          )
          testAnnotations[examples.methods.NoCompanionClass] <==> Data.map(
            "Type.annotations" -> Data.list(
              Data("hearth.examples.methods.ExampleAnnotation2")
            )
          )
        }
      }

      test("methods: Type.annotations type comparison") {
        import TypesFixtures.testAnnotationTypeComparison

        test("ExampleAnnotation is recognized by type") {
          testAnnotationTypeComparison[examples.methods.Trait] <==> Data.map(
            "annotations" -> Data.list(
              Data.map(
                "prettyPrint" -> Data("hearth.examples.methods.ExampleAnnotation"),
                "type" -> Data("hearth.examples.methods.ExampleAnnotation"),
                "<:< ExampleAnnotation" -> Data(true),
                "=:= ExampleAnnotation" -> Data(true),
                "<:< ExampleAnnotation2" -> Data(false),
                "=:= ExampleAnnotation2" -> Data(false)
              )
            )
          )
        }

        test("ExampleAnnotation2 is recognized by type") {
          testAnnotationTypeComparison[examples.methods.NoCompanionClass] <==> Data.map(
            "annotations" -> Data.list(
              Data.map(
                "prettyPrint" -> Data("hearth.examples.methods.ExampleAnnotation2"),
                "type" -> Data("hearth.examples.methods.ExampleAnnotation2"),
                "<:< ExampleAnnotation" -> Data(false),
                "=:= ExampleAnnotation" -> Data(false),
                "<:< ExampleAnnotation2" -> Data(true),
                "=:= ExampleAnnotation2" -> Data(true)
              )
            )
          )
        }
      }

      group(
        "methods: Type.{isPrimitive, isJvmBuiltIn, isAbstract, isFinal, isClass, isTuple, notJvmBuiltInClass, isPlainOldJavaObject, isJavaBean, isSealed, isJavaEnum, isJavaEnumValue, isCase, isObject, isVal, isCaseClass, isCaseObject, isCaseVal, isAvailableHere}, expected behavior"
      ) {
        import TypesFixtures.{testFlags, testChildrenFlags}

        test("for primitive types") {
          List(
            testFlags[Boolean],
            testFlags[Byte],
            testFlags[Short],
            testFlags[Int],
            testFlags[Long],
            testFlags[Float],
            testFlags[Double],
            testFlags[Char]
          ).foreach {
            _ <==> Data.map(
              "Type.isPrimitive" -> Data(true),
              "Type.isArray" -> Data(false),
              "Type.isIArray" -> Data(false),
              "Type.isJvmBuiltIn" -> Data(true),
              "Type.isAbstract" -> Data(false),
              "Type.isFinal" -> Data(true),
              "Type.isClass" -> Data(true),
              "Type.isTypeSystemSpecial" -> Data(false),
              "Type.isOpaqueType" -> Data(false),
              "Type.isTuple" -> Data(false),
              "Type.isNamedTuple" -> Data(false),
              "Type.isUnionType" -> Data(false),
              "Type.notJvmBuiltInClass" -> Data(false),
              "Type.isPlainOldJavaObject" -> Data(false),
              "Type.isJavaBean" -> Data(false),
              "Type.isSealed" -> Data(false),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(false),
              "Type.isCase" -> Data(false),
              "Type.isObject" -> Data(false),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(false),
              "Type.isCaseObject" -> Data(false),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(true),
              "Type.isAvailable(AtCallSite)" -> Data(true)
            )
          }
        }

        // Pins the current behavior of predicates for wildcard (Scala 3) / existential (Scala 2) type arguments.
        test("for wildcard type arguments (pinned current behavior)") {
          testFlags[List[?]] <==> Data.map(
            "Type.isPrimitive" -> Data(false),
            "Type.isArray" -> Data(false),
            "Type.isIArray" -> Data(false),
            "Type.isJvmBuiltIn" -> Data(false),
            "Type.isAbstract" -> Data(true),
            "Type.isFinal" -> Data(false),
            "Type.isClass" -> Data(true),
            "Type.isTypeSystemSpecial" -> Data(false),
            "Type.isOpaqueType" -> Data(false),
            "Type.isTuple" -> Data(false),
            "Type.isNamedTuple" -> Data(false),
            "Type.isUnionType" -> Data(false),
            "Type.notJvmBuiltInClass" -> Data(true),
            "Type.isPlainOldJavaObject" -> Data(false),
            "Type.isJavaBean" -> Data(false),
            "Type.isSealed" -> Data(true),
            "Type.isJavaEnum" -> Data(false),
            "Type.isJavaEnumValue" -> Data(false),
            "Type.isEnumeration" -> Data(false),
            "Type.isCase" -> Data(false),
            "Type.isObject" -> Data(false),
            "Type.isVal" -> Data(false),
            "Type.isCaseClass" -> Data(false),
            "Type.isCaseObject" -> Data(false),
            "Type.isCaseVal" -> Data(false),
            "Type.isAvailable(Everywhere)" -> Data(true),
            "Type.isAvailable(AtCallSite)" -> Data(true)
          )
        }

        test("for built-in types") {

          testFlags[Unit] <==> Data.map(
            // scalac's `isPrimitiveValueClass` counts `Unit`, so for parity Hearth's `isPrimitive` does too.
            "Type.isPrimitive" -> Data(true),
            "Type.isArray" -> Data(false),
            "Type.isIArray" -> Data(false),
            "Type.isJvmBuiltIn" -> Data(true),
            "Type.isAbstract" -> Data(false),
            "Type.isFinal" -> Data(true),
            "Type.isClass" -> Data(true),
            "Type.isTypeSystemSpecial" -> Data(false),
            "Type.isOpaqueType" -> Data(false),
            "Type.isTuple" -> Data(false),
            "Type.isNamedTuple" -> Data(false),
            "Type.isUnionType" -> Data(false),
            "Type.notJvmBuiltInClass" -> Data(false),
            "Type.isPlainOldJavaObject" -> Data(false),
            "Type.isJavaBean" -> Data(false),
            "Type.isSealed" -> Data(false),
            "Type.isJavaEnum" -> Data(false),
            "Type.isJavaEnumValue" -> Data(false),
            "Type.isEnumeration" -> Data(false),
            "Type.isCase" -> Data(false),
            "Type.isObject" -> Data(false),
            "Type.isVal" -> Data(false),
            "Type.isCaseClass" -> Data(false),
            "Type.isCaseObject" -> Data(false),
            "Type.isCaseVal" -> Data(false),
            "Type.isAvailable(Everywhere)" -> Data(true),
            "Type.isAvailable(AtCallSite)" -> Data(true)
          )

          testFlags[String] <==> Data.map(
            "Type.isPrimitive" -> Data(false),
            "Type.isArray" -> Data(false),
            "Type.isIArray" -> Data(false),
            "Type.isJvmBuiltIn" -> Data(true),
            "Type.isAbstract" -> Data(false),
            "Type.isFinal" -> Data(true),
            "Type.isClass" -> Data(true),
            "Type.isTypeSystemSpecial" -> Data(false),
            "Type.isOpaqueType" -> Data(false),
            "Type.isTuple" -> Data(false),
            "Type.isNamedTuple" -> Data(false),
            "Type.isUnionType" -> Data(false),
            "Type.notJvmBuiltInClass" -> Data(false),
            "Type.isPlainOldJavaObject" -> Data(false),
            "Type.isJavaBean" -> Data(false),
            "Type.isSealed" -> Data(false),
            "Type.isJavaEnum" -> Data(false),
            "Type.isJavaEnumValue" -> Data(false),
            "Type.isEnumeration" -> Data(false),
            "Type.isCase" -> Data(false),
            "Type.isObject" -> Data(false),
            "Type.isVal" -> Data(false),
            "Type.isCaseClass" -> Data(false),
            "Type.isCaseObject" -> Data(false),
            "Type.isCaseVal" -> Data(false),
            "Type.isAvailable(Everywhere)" -> Data(true),
            "Type.isAvailable(AtCallSite)" -> Data(true)
          )

          testFlags[Array[Int]] <==> Data.map(
            "Type.isPrimitive" -> Data(false),
            "Type.isArray" -> Data(true),
            "Type.isIArray" -> Data(false),
            "Type.isJvmBuiltIn" -> Data(true),
            "Type.isAbstract" -> Data(false),
            "Type.isFinal" -> Data(true),
            "Type.isClass" -> Data(false),
            "Type.isTypeSystemSpecial" -> Data(false),
            "Type.isOpaqueType" -> Data(false),
            "Type.isTuple" -> Data(false),
            "Type.isNamedTuple" -> Data(false),
            "Type.isUnionType" -> Data(false),
            "Type.notJvmBuiltInClass" -> Data(false),
            "Type.isPlainOldJavaObject" -> Data(false),
            "Type.isJavaBean" -> Data(false),
            "Type.isSealed" -> Data(false),
            "Type.isJavaEnum" -> Data(false),
            "Type.isJavaEnumValue" -> Data(false),
            "Type.isEnumeration" -> Data(false),
            "Type.isCase" -> Data(false),
            "Type.isObject" -> Data(false),
            "Type.isVal" -> Data(false),
            "Type.isCaseClass" -> Data(false),
            "Type.isCaseObject" -> Data(false),
            "Type.isCaseVal" -> Data(false),
            "Type.isAvailable(Everywhere)" -> Data(true),
            "Type.isAvailable(AtCallSite)" -> Data(true)
          )
        }

        test("for top-level classes (non-sealed)") {
          List(
            testFlags[examples.classes.ExampleTrait] -> ((true, false, false, false)),
            testFlags[examples.classes.ExampleTraitWithTypeParam[Int]] -> ((true, false, false, false)),
            testFlags[examples.classes.ExampleAbstractClass] -> ((true, false, false, false)),
            testFlags[examples.classes.ExampleAbstractClassWithTypeParam[Int]] -> ((true, false, false, false)),
            testFlags[examples.classes.ExampleClass] -> ((false, true, false, true)),
            testFlags[examples.classes.ExampleClassWithTypeParam[Int]] -> ((false, true, false, true)),
            testFlags[examples.classes.ExampleCaseClass] -> ((false, false, true, false)),
            testFlags[examples.classes.ExampleCaseClassWithTypeParam[Int]] -> ((false, false, true, false))
          ).foreach { case (actual, (isAbstract, isFinal, isCase, isJavaBean)) =>
            actual <==> Data.map(
              "Type.isPrimitive" -> Data(false),
              "Type.isArray" -> Data(false),
              "Type.isIArray" -> Data(false),
              "Type.isJvmBuiltIn" -> Data(false),
              "Type.isAbstract" -> Data(isAbstract),
              "Type.isFinal" -> Data(isFinal),
              "Type.isClass" -> Data(true),
              "Type.isTypeSystemSpecial" -> Data(false),
              "Type.isOpaqueType" -> Data(false),
              "Type.isTuple" -> Data(false),
              "Type.isNamedTuple" -> Data(false),
              "Type.isUnionType" -> Data(false),
              "Type.notJvmBuiltInClass" -> Data(true),
              "Type.isPlainOldJavaObject" -> Data(!isAbstract),
              "Type.isJavaBean" -> Data(isJavaBean),
              "Type.isSealed" -> Data(false),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(false),
              "Type.isCase" -> Data(isCase),
              "Type.isObject" -> Data(false),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(isCase),
              "Type.isCaseObject" -> Data(false),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(true),
              "Type.isAvailable(AtCallSite)" -> Data(true)
            )
          }
        }

        test("for inner classes (non-sealed)") {
          @unused @nowarn
          trait ExampleTrait
          @unused @nowarn
          trait ExampleTraitWithTypeParam[A]

          @unused @nowarn
          abstract class ExampleAbstractClass
          @unused @nowarn
          abstract class ExampleAbstractClassWithTypeParam[A]

          @unused @nowarn
          final class ExampleClass
          @unused @nowarn
          final class ExampleClassWithTypeParam[A]

          @unused @nowarn
          case class ExampleCaseClass(a: Int)
          @unused @nowarn
          case class ExampleCaseClassWithTypeParam[A](a: A)

          List(
            testFlags[ExampleTrait] -> ((true, false, false, false)),
            testFlags[ExampleTraitWithTypeParam[Int]] -> ((true, false, false, false)),
            testFlags[ExampleAbstractClass] -> ((true, false, false, false)),
            testFlags[ExampleAbstractClassWithTypeParam[Int]] -> ((true, false, false, false)),
            testFlags[ExampleClass] -> ((false, true, false, true)),
            testFlags[ExampleClassWithTypeParam[Int]] -> ((false, true, false, true)),
            testFlags[ExampleCaseClass] -> ((false, false, true, false)),
            testFlags[ExampleCaseClassWithTypeParam[Int]] -> ((false, false, true, false))
          ).foreach { case (actual, (isAbstract, isFinal, isCase, isJavaBean)) =>
            actual <==> Data.map(
              "Type.isPrimitive" -> Data(false),
              "Type.isArray" -> Data(false),
              "Type.isIArray" -> Data(false),
              "Type.isJvmBuiltIn" -> Data(false),
              "Type.isAbstract" -> Data(isAbstract),
              "Type.isFinal" -> Data(isFinal),
              "Type.isClass" -> Data(true),
              "Type.isTypeSystemSpecial" -> Data(false),
              "Type.isOpaqueType" -> Data(false),
              "Type.isTuple" -> Data(false),
              "Type.isNamedTuple" -> Data(false),
              "Type.isUnionType" -> Data(false),
              "Type.notJvmBuiltInClass" -> Data(true),
              "Type.isPlainOldJavaObject" -> Data(!isAbstract),
              "Type.isJavaBean" -> Data(isJavaBean),
              "Type.isSealed" -> Data(false),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(false),
              "Type.isCase" -> Data(isCase),
              "Type.isObject" -> Data(false),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(isCase),
              "Type.isCaseObject" -> Data(false),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(true),
              "Type.isAvailable(AtCallSite)" -> Data(true)
            )
          }
        }

        test("for enumerations") {
          List(
            testFlags[examples.enums.WeekDay.type] -> ((false, true, false, true, false, true)),
            testFlags[examples.enums.Planet.type] -> ((false, true, false, true, false, true)),
            testFlags[examples.enums.WeekDay.Value] -> ((false, false, false, false, false, true)),
            testFlags[examples.enums.Planet.Value] -> ((false, false, false, false, false, true)),
            testFlags[examples.enums.ExampleSealedTrait] -> ((true, false, true, false, false, false)),
            testFlags[examples.enums.ExampleSealedTraitWithTypeParam[Int]] -> ((true, false, true, false, false,
              false)),
            testFlags[examples.enums.ExampleSealedTraitGADT[Unit]] -> ((true, false, true, false, false, false))
          ).foreach { case (actual, (isAbstract, isFinal, isSealed, isObject, isJavaBean, isEnumeration)) =>
            actual <==> Data.map(
              "Type.isPrimitive" -> Data(false),
              "Type.isArray" -> Data(false),
              "Type.isIArray" -> Data(false),
              "Type.isJvmBuiltIn" -> Data(false),
              "Type.isAbstract" -> Data(isAbstract),
              "Type.isFinal" -> Data(isFinal),
              "Type.isClass" -> Data(true),
              "Type.isTypeSystemSpecial" -> Data(false),
              "Type.isOpaqueType" -> Data(false),
              "Type.isTuple" -> Data(false),
              "Type.isNamedTuple" -> Data(false),
              "Type.isUnionType" -> Data(false),
              "Type.notJvmBuiltInClass" -> Data(true),
              "Type.isPlainOldJavaObject" -> Data(!isAbstract && !isSealed && !isEnumeration),
              "Type.isJavaBean" -> Data(isJavaBean),
              "Type.isSealed" -> Data(isSealed),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(isEnumeration),
              "Type.isCase" -> Data(false),
              "Type.isObject" -> Data(isObject),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(false),
              "Type.isCaseObject" -> Data(false),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(true),
              "Type.isAvailable(AtCallSite)" -> Data(true)
            )
          }

          testChildrenFlags[examples.enums.ExampleSealedTrait] <==> Data.map(
            "ExampleSealedTraitClass" -> Data.map(
              "Type.isSealed" -> Data(false),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(false),
              "Type.isCase" -> Data(true),
              "Type.isObject" -> Data(false),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(true),
              "Type.isCaseObject" -> Data(false),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(true),
              "Type.isAvailable(AtCallSite)" -> Data(true)
            ),
            "ExampleSealedTraitObject" -> Data.map(
              "Type.isSealed" -> Data(false),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(false),
              "Type.isCase" -> Data(true),
              "Type.isObject" -> Data(true),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(false),
              "Type.isCaseObject" -> Data(true),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(true),
              "Type.isAvailable(AtCallSite)" -> Data(true)
            )
          )
          testChildrenFlags[examples.enums.ExampleSealedTraitWithTypeParam[Int]] <==> Data.map(
            "ExampleSealedTraitWithTypeParamClass" -> Data.map(
              "Type.isSealed" -> Data(false),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(false),
              "Type.isCase" -> Data(true),
              "Type.isObject" -> Data(false),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(true),
              "Type.isCaseObject" -> Data(false),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(true),
              "Type.isAvailable(AtCallSite)" -> Data(true)
            ),
            "ExampleSealedTraitWithTypeParamObject" -> Data.map(
              "Type.isSealed" -> Data(false),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(false),
              "Type.isCase" -> Data(true),
              "Type.isObject" -> Data(true),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(false),
              "Type.isCaseObject" -> Data(true),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(true),
              "Type.isAvailable(AtCallSite)" -> Data(true)
            )
          )
          testChildrenFlags[examples.enums.ExampleSealedTraitGADT[Unit]] <==> Data.map(
            "ExampleSealedTraitWithTypeParamClass" -> Data.map(
              "Type.isSealed" -> Data(false),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(false),
              "Type.isCase" -> Data(true),
              "Type.isObject" -> Data(false),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(true),
              "Type.isCaseObject" -> Data(false),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(true),
              "Type.isAvailable(AtCallSite)" -> Data(true)
            ),
            "ExampleSealedTraitWithTypeParamObject" -> Data.map(
              "Type.isSealed" -> Data(false),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(false),
              "Type.isCase" -> Data(true),
              "Type.isObject" -> Data(true),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(false),
              "Type.isCaseObject" -> Data(true),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(true),
              "Type.isAvailable(AtCallSite)" -> Data(true)
            )
          )
          testChildrenFlags[examples.enums.ScopeVisibility] <==> Data.map(
            "Public" -> Data.map(
              "Type.isSealed" -> Data(false),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(false),
              "Type.isCase" -> Data(true),
              "Type.isObject" -> Data(true),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(false),
              "Type.isCaseObject" -> Data(true),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(true),
              "Type.isAvailable(AtCallSite)" -> Data(true)
            ),
            "HearthPrivate" -> Data.map(
              "Type.isSealed" -> Data(false),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(false),
              "Type.isCase" -> Data(true),
              "Type.isObject" -> Data(true),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(false),
              "Type.isCaseObject" -> Data(true),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(false),
              "Type.isAvailable(AtCallSite)" -> Data(true)
            ),
            "HearthExamplesPrivate" -> Data.map(
              "Type.isSealed" -> Data(false),
              "Type.isJavaEnum" -> Data(false),
              "Type.isJavaEnumValue" -> Data(false),
              "Type.isEnumeration" -> Data(false),
              "Type.isCase" -> Data(true),
              "Type.isObject" -> Data(true),
              "Type.isVal" -> Data(false),
              "Type.isCaseClass" -> Data(false),
              "Type.isCaseObject" -> Data(true),
              "Type.isCaseVal" -> Data(false),
              "Type.isAvailable(Everywhere)" -> Data(false),
              "Type.isAvailable(AtCallSite)" -> Data(false)
            )
          )
        }
      }

      group("methods: Type.{opaqueUnderlyingType} expected behavior") {
        import TypesFixtures.testOpaqueUnderlyingType

        // Scala 3-only opaque types are tested in TypesScala3Spec; on Scala 2 the API always returns None.
        test("for non-opaque types") {
          testOpaqueUnderlyingType[String] <==> Data.map(
            "Type.isOpaqueType" -> Data(false),
            "Type.opaqueUnderlyingType" -> Data("<no underlying type>")
          )
          testOpaqueUnderlyingType[examples.classes.ExampleCaseClass] <==> Data.map(
            "Type.isOpaqueType" -> Data(false),
            "Type.opaqueUnderlyingType" -> Data("<no underlying type>")
          )
        }
      }

      group("methods: <:<, =:=, expected behavior") {
        import TypesFixtures.testComparisons

        test("for primitive types") {
          testComparisons[Boolean, Boolean] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[Boolean, true] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[true, Boolean] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )

          testComparisons[Byte, Byte] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          @scala.annotation.unused
          type Byte1 = 1 & Byte // force treating it as Byte literal type
          testComparisons[Byte, Byte1] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[Byte1, Byte] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )

          testComparisons[Short, Short] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          @scala.annotation.unused
          type Short1 = 1 & Short // force treating it as Short literal type
          testComparisons[Short, Short1] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[Short1, Short] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )

          testComparisons[Int, Int] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[Int, 1] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[1, Int] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )

          testComparisons[Long, Long] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[Long, 1L] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[1L, Long] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )

          testComparisons[Float, Float] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[Float, 1.0f] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[1.0f, Float] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )

          testComparisons[Double, Double] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[Double, 1.0] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[1.0, Double] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )

          testComparisons[Char, Char] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[Char, 'a'] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons['a', Char] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )
        }

        test("for built-in types") {
          testComparisons[String, String] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[String, "a"] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons["a", String] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )

          testComparisons[Unit, Unit] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )

          testComparisons[Array[Int], Array[Int]] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[Array[Int], Array[1]] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[Array[1], Array[Int]] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
        }

        test("for top-level classes (non-sealed)") {
          testComparisons[examples.classes.ExampleTrait, examples.classes.ExampleTrait] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )

          testComparisons[examples.classes.ExampleTraitWithTypeParam[Int], examples.classes.ExampleTraitWithTypeParam[
            Int
          ]] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[examples.classes.ExampleTraitWithTypeParam[Int], examples.classes.ExampleTraitWithTypeParam[
            Float
          ]] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )

          testComparisons[examples.classes.ExampleAbstractClass, examples.classes.ExampleAbstractClass] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )

          testComparisons[examples.classes.ExampleAbstractClassWithTypeParam[
            Int
          ], examples.classes.ExampleAbstractClassWithTypeParam[Int]] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[examples.classes.ExampleAbstractClassWithTypeParam[
            Int
          ], examples.classes.ExampleAbstractClassWithTypeParam[Float]] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )

          testComparisons[examples.classes.ExampleClass, examples.classes.ExampleClass] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[examples.classes.ExampleClass, examples.classes.ExampleClassWithTypeParam[Int]] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )

          testComparisons[examples.classes.ExampleCaseClass, examples.classes.ExampleCaseClass] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[examples.classes.ExampleCaseClass, examples.classes.ExampleCaseClassWithTypeParam[
            Int
          ]] <==> Data
            .map(
              "<:<" -> Data(false),
              "=:=" -> Data(false)
            )

          testComparisons[examples.classes.ExampleCaseClassWithTypeParam[
            Int
          ], examples.classes.ExampleCaseClassWithTypeParam[Int]] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[examples.classes.ExampleCaseClassWithTypeParam[
            Int
          ], examples.classes.ExampleCaseClassWithTypeParam[Float]] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
        }

        test("for inner classes (non-sealed)") {
          @unused @nowarn
          trait ExampleTrait
          @unused @nowarn
          trait ExampleTraitWithTypeParam[A]

          @unused @nowarn
          abstract class ExampleAbstractClass
          @unused @nowarn
          abstract class ExampleAbstractClassWithTypeParam[A]

          @unused @nowarn
          final class ExampleClass
          @unused @nowarn
          final class ExampleClassWithTypeParam[A]

          @unused @nowarn
          case class ExampleCaseClass(a: Int)
          @unused @nowarn
          case class ExampleCaseClassWithTypeParam[A](a: A)

          testComparisons[ExampleTrait, ExampleTrait] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )

          testComparisons[ExampleTraitWithTypeParam[Int], ExampleTraitWithTypeParam[Int]] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[ExampleTraitWithTypeParam[Int], ExampleTraitWithTypeParam[Float]] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )

          testComparisons[ExampleAbstractClass, ExampleAbstractClass] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )

          testComparisons[ExampleAbstractClassWithTypeParam[Int], ExampleAbstractClassWithTypeParam[Int]] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[ExampleAbstractClassWithTypeParam[Int], ExampleAbstractClassWithTypeParam[Float]] <==> Data
            .map(
              "<:<" -> Data(false),
              "=:=" -> Data(false)
            )

          testComparisons[ExampleClass, ExampleClass] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[ExampleClass, ExampleClassWithTypeParam[Int]] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )

          testComparisons[ExampleCaseClass, ExampleCaseClass] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[ExampleCaseClass, ExampleCaseClassWithTypeParam[Int]] <==> Data
            .map(
              "<:<" -> Data(false),
              "=:=" -> Data(false)
            )

          testComparisons[ExampleCaseClassWithTypeParam[Int], ExampleCaseClassWithTypeParam[Int]] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[ExampleCaseClassWithTypeParam[Int], ExampleCaseClassWithTypeParam[Float]] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
        }

        test("for enumerations") {
          testComparisons[examples.enums.WeekDay.Value, examples.enums.WeekDay.Value] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[examples.enums.Planet.Value, examples.enums.Planet.Value] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[examples.enums.WeekDay.Value, examples.enums.Planet.Value] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
        }

        test("for top-level classes (sealed)") {
          testComparisons[examples.enums.ExampleSealedTrait, examples.enums.ExampleSealedTrait] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[
            examples.enums.ExampleSealedTrait,
            examples.enums.ExampleSealedTrait.ExampleSealedTraitClass
          ] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[
            examples.enums.ExampleSealedTrait.ExampleSealedTraitClass,
            examples.enums.ExampleSealedTrait
          ] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )
          testComparisons[
            examples.enums.ExampleSealedTrait,
            examples.enums.ExampleSealedTrait.ExampleSealedTraitObject.type
          ] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[
            examples.enums.ExampleSealedTrait.ExampleSealedTraitObject.type,
            examples.enums.ExampleSealedTrait
          ] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )

          testComparisons[
            examples.enums.ExampleSealedTraitWithTypeParam[Int],
            examples.enums.ExampleSealedTraitWithTypeParam[Int]
          ] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[
            examples.enums.ExampleSealedTraitWithTypeParam[Int],
            examples.enums.ExampleSealedTraitWithTypeParam[Float]
          ] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[
            examples.enums.ExampleSealedTraitWithTypeParam[Int],
            examples.enums.ExampleSealedTraitWithTypeParam.ExampleSealedTraitWithTypeParamClass[Int]
          ] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[
            examples.enums.ExampleSealedTraitWithTypeParam.ExampleSealedTraitWithTypeParamClass[Int],
            examples.enums.ExampleSealedTraitWithTypeParam[Int]
          ] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )
          testComparisons[
            examples.enums.ExampleSealedTraitWithTypeParam[Int],
            examples.enums.ExampleSealedTraitWithTypeParam.ExampleSealedTraitWithTypeParamObject.type
          ] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[
            examples.enums.ExampleSealedTraitWithTypeParam.ExampleSealedTraitWithTypeParamObject.type,
            examples.enums.ExampleSealedTraitWithTypeParam[Int]
          ] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )

          testComparisons[
            examples.enums.ExampleSealedTraitGADT[Unit],
            examples.enums.ExampleSealedTraitGADT[Unit]
          ] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(true)
          )
          testComparisons[
            examples.enums.ExampleSealedTraitGADT[Unit],
            examples.enums.ExampleSealedTraitGADT[String]
          ] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[
            examples.enums.ExampleSealedTraitGADT[String],
            examples.enums.ExampleSealedTraitGADT.ExampleSealedTraitWithTypeParamClass
          ] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[
            examples.enums.ExampleSealedTraitGADT.ExampleSealedTraitWithTypeParamClass,
            examples.enums.ExampleSealedTraitGADT[String]
          ] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )
          testComparisons[
            examples.enums.ExampleSealedTraitGADT[String],
            examples.enums.ExampleSealedTraitGADT.ExampleSealedTraitWithTypeParamClass
          ] <==> Data.map(
            "<:<" -> Data(false),
            "=:=" -> Data(false)
          )
          testComparisons[
            examples.enums.ExampleSealedTraitGADT.ExampleSealedTraitWithTypeParamClass,
            examples.enums.ExampleSealedTraitGADT[String]
          ] <==> Data.map(
            "<:<" -> Data(true),
            "=:=" -> Data(false)
          )
        }
      }

      // Type-hierarchy accessors. The full parent/baseClass lists vary across platform & version (Object/Any/
      // Serializable/Product orderings), so we assert stable membership facts rather than exact lists.
      group("methods: Type.{isTrait, parents, baseClasses}") {
        import TypesFixtures.testTypeHierarchy

        test("a case class subtype of a sealed trait has the sealed trait among its parents and base classes") {
          testTypeHierarchy[
            examples.enums.ExampleSealedTrait.ExampleSealedTraitClass,
            examples.enums.ExampleSealedTrait
          ] <==> Data.map(
            "isTrait" -> Data(false),
            "parentContainsParent" -> Data(true),
            "baseClassesContainsParent" -> Data(true),
            "baseClassesContainsSelf" -> Data(true),
            "baseClassesContainsAny" -> Data(true),
            "baseClassesAtLeastParents" -> Data(true)
          )
        }

        test("a sealed trait reports isTrait=true and lists itself and Any among its base classes") {
          testTypeHierarchy[examples.enums.ExampleSealedTrait, scala.Any] <==> Data.map(
            "isTrait" -> Data(true),
            "parentContainsParent" -> Data(false),
            "baseClassesContainsParent" -> Data(true),
            "baseClassesContainsSelf" -> Data(true),
            "baseClassesContainsAny" -> Data(true),
            "baseClassesAtLeastParents" -> Data(true)
          )
        }

        test("a generic class lists its parents with the type arguments resolved") {
          testTypeHierarchy[
            examples.classes.ExampleGenericChild[Int],
            examples.classes.ExampleGenericParent[List[Int]]
          ] <==> Data.map(
            "isTrait" -> Data(false),
            "parentContainsParent" -> Data(true),
            "baseClassesContainsParent" -> Data(true),
            "baseClassesContainsSelf" -> Data(true),
            "baseClassesContainsAny" -> Data(true),
            "baseClassesAtLeastParents" -> Data(true)
          )
        }

        test("a final class is not a trait") {
          testTypeHierarchy[examples.classes.ExampleClass, scala.Any] <==> Data.map(
            "isTrait" -> Data(false),
            "parentContainsParent" -> Data(false),
            "baseClassesContainsParent" -> Data(true),
            "baseClassesContainsSelf" -> Data(true),
            "baseClassesContainsAny" -> Data(true),
            "baseClassesAtLeastParents" -> Data(true)
          )
        }
      }

      group("methods: UntypedType.lambdaOver, expected behavior") {
        import TypesFixtures.{
          testLambdaOverInvalidParams,
          testLambdaOverProperType,
          testLambdaOverTwoTypes,
          testLambdaOverTypeConstructor
        }
        import examples.typelambdas.{EitherTLike, Marker, Marker2, MarkerK}

        test("abstracting over a type constructor builds [F[_]] =>> T[F], which applies and summons like an alias") {
          testLambdaOverTypeConstructor[EitherTLike[MarkerK, String, Int], EitherTLike[Option, String, Int]] <==> Data
            .map(
              "lambda" -> Data(
                "[MarkerK[_]] =>> hearth.examples.typelambdas.EitherTLike[MarkerK, java.lang.String, scala.Int]"
              ),
              "appliedToOption" -> Data(
                "hearth.examples.typelambdas.EitherTLike[scala.Option, java.lang.String, scala.Int]"
              ),
              "appliedToOption =:= expected" -> Data(true),
              "appliedToList" -> Data(
                "hearth.examples.typelambdas.EitherTLike[scala.collection.immutable.List, java.lang.String, scala.Int]"
              ),
              "applyTypeArgs(Option) =:= expected" -> Data(true),
              "=:= EitherTOfStringInt alias" -> Data(true),
              "AlgTC instance found" -> Data(true)
            )
        }

        test("abstracting over a type constructor builds a lambda that does not match instances of other lambdas") {
          testLambdaOverTypeConstructor[EitherTLike[MarkerK, String, Long], EitherTLike[Option, String, Long]] <==> Data
            .map(
              "lambda" -> Data(
                "[MarkerK[_]] =>> hearth.examples.typelambdas.EitherTLike[MarkerK, java.lang.String, scala.Long]"
              ),
              "appliedToOption" -> Data(
                "hearth.examples.typelambdas.EitherTLike[scala.Option, java.lang.String, scala.Long]"
              ),
              "appliedToOption =:= expected" -> Data(true),
              "appliedToList" -> Data(
                "hearth.examples.typelambdas.EitherTLike[scala.collection.immutable.List, java.lang.String, scala.Long]"
              ),
              "applyTypeArgs(Option) =:= expected" -> Data(true),
              "=:= EitherTOfStringInt alias" -> Data(false),
              "AlgTC instance found" -> Data(false)
            )
        }

        test("abstracting over a proper type builds [A] =>> T[A], usable as a Ctor1") {
          testLambdaOverProperType[Map[String, Marker], Map[String, Int]] <==> Data.map(
            "lambda" -> Data("[Marker] =>> scala.collection.immutable.Map[java.lang.String, Marker]"),
            "appliedToInt" -> Data("scala.collection.immutable.Map[java.lang.String, scala.Int]"),
            "appliedToInt =:= expected" -> Data(true),
            "CtorTC instance found" -> Data(true)
          )
        }

        test("abstracting over 2 types builds [A, B] =>> T[A, B], usable as a Ctor2") {
          testLambdaOverTwoTypes[Either[Marker2, List[Marker]], Either[String, List[Int]]] <==> Data.map(
            "appliedToIntString" -> Data(
              "scala.util.Either[java.lang.String, scala.collection.immutable.List[scala.Int]]"
            ),
            "appliedToIntString =:= expected" -> Data(true)
          )
        }

        test("abstracting over no types, an applied type or the same type twice is an error") {
          testLambdaOverInvalidParams <==> Data.map(
            "no params" -> Data("no types to abstract over were given"),
            "applied type" -> Data("scala.Option[scala.Int] is not a named type without type arguments"),
            "duplicated param" -> Data(
              "types to abstract over are not distinct: hearth.examples.typelambdas.Marker, hearth.examples.typelambdas.Marker"
            )
          )
        }
      }

      group("methods: Type.{typeArguments, decompose1, decompose2}, Ctor.sameTypeConstructorAs, expected behavior") {
        import TypesFixtures.{
          testTypeArguments,
          testDecompose1,
          testDecompose2,
          testMiniFunctorDerivation,
          testDecomposeSummonName,
          testCtorK1FromDiscoveredParts
        }

        test("isProperType tells proper types from type constructors and wildcards") {
          import TypesFixtures.testIsProperType
          import examples.proper_types.*
          def properness(self: Boolean, arguments: Boolean*): Data =
            Data.map("isProperType" -> Data(self), "typeArguments" -> Data.list(arguments.map(Data(_))*))
          def inGenericMethod[F[_], A]: Data = testIsProperType[OfKinds[F, A]]

          testIsProperType[Int] <==> properness(self = true)
          testIsProperType[List[Int]] <==> properness(self = true, true)
          testIsProperType[OfKind[List]] <==> properness(self = true, false)
          testIsProperType[OfKind[aliases.StringOr]] <==> properness(self = true, false)
          inGenericMethod[List, Int] <==> properness(self = true, false, true)
        }

        test("typeArguments returns type arguments of applied types and Nil otherwise") {
          testTypeArguments[List[Int]] <==> Data.map(
            "Type.typeArguments" -> Data.list(Data("scala.Int"))
          )
          testTypeArguments[Map[String, Int]] <==> Data.map(
            "Type.typeArguments" -> Data.list(Data("java.lang.String"), Data("scala.Int"))
          )
          testTypeArguments[Int] <==> Data.map(
            "Type.typeArguments" -> Data.list()
          )
        }

        test("decompose1 on an applied unary type returns a re-applicable Ctor1 and the type argument") {
          testDecompose1[List[Int]] <==> Data.map(
            "decomposed" -> Data(true),
            "arg" -> Data("scala.Int"),
            "reappliedToString" -> Data("scala.collection.immutable.List[java.lang.String]"),
            "sameCtorAsList" -> Data(true),
            "sameCtorAsOption" -> Data(false),
            "sameCtorAsSelf" -> Data(true)
          )
          testDecompose1[Option[String]] <==> Data.map(
            "decomposed" -> Data(true),
            "arg" -> Data("java.lang.String"),
            "reappliedToString" -> Data("scala.Option[java.lang.String]"),
            "sameCtorAsList" -> Data(false),
            "sameCtorAsOption" -> Data(true),
            "sameCtorAsSelf" -> Data(true)
          )
        }

        test("decompose1 on a non-applied type or a non-unary applied type returns None") {
          testDecompose1[Int] <==> Data.map("decomposed" -> Data(false))
          testDecompose1[String] <==> Data.map("decomposed" -> Data(false))
          testDecompose1[Map[String, Int]] <==> Data.map("decomposed" -> Data(false))
        }

        test("decompose2 on an applied binary type returns a re-applicable Ctor2 and the type arguments") {
          testDecompose2[Map[String, Int]] <==> Data.map(
            "decomposed" -> Data(true),
            "arg1" -> Data("java.lang.String"),
            "arg2" -> Data("scala.Int"),
            "reappliedToStringInt" -> Data("scala.collection.immutable.Map[java.lang.String, scala.Int]"),
            "sameCtorAsMap" -> Data(true),
            "sameCtorAsEither" -> Data(false)
          )
          testDecompose2[Either[Int, String]] <==> Data.map(
            "decomposed" -> Data(true),
            "arg1" -> Data("scala.Int"),
            "arg2" -> Data("java.lang.String"),
            "reappliedToStringInt" -> Data("scala.util.Either[java.lang.String, scala.Int]"),
            "sameCtorAsMap" -> Data(false),
            "sameCtorAsEither" -> Data(true)
          )
          testDecompose2[List[Int]] <==> Data.map("decomposed" -> Data(false))
          testDecompose2[Int] <==> Data.map("decomposed" -> Data(false))
        }

        test("decompose1/decompose2 dealias before decomposing") {
          @scala.annotation.unused
          type StringMap[V] = Map[String, V]
          testDecompose1[StringMap[Int]] <==> Data.map("decomposed" -> Data(false))
          testDecompose2[StringMap[Int]] <==> Data.map(
            "decomposed" -> Data(true),
            "arg1" -> Data("java.lang.String"),
            "arg2" -> Data("scala.Int"),
            "reappliedToStringInt" -> Data("scala.collection.immutable.Map[java.lang.String, scala.Int]"),
            "sameCtorAsMap" -> Data(true),
            "sameCtorAsEither" -> Data(false)
          )
        }

        test("mini-Functor derivation: discover each field's constructor, compare, re-apply, summon type class") {
          testMiniFunctorDerivation[examples.kinds.Box[Int]] <==> Data.map(
            "items" -> Data.map(
              "arg" -> Data("scala.Int"),
              "reappliedToString" -> Data("scala.collection.immutable.List[java.lang.String]"),
              "isList" -> Data(true),
              "isOption" -> Data(false),
              "myTCInstanceFound" -> Data(true)
            ),
            "maybe" -> Data.map(
              "arg" -> Data("scala.Int"),
              "reappliedToString" -> Data("scala.Option[java.lang.String]"),
              "isList" -> Data(false),
              "isOption" -> Data(true),
              "myTCInstanceFound" -> Data(true)
            )
          )
        }

        test("summoning a type-class instance for a discovered constructor finds the RIGHT instance") {
          testDecomposeSummonName[List[Int]] <==> "MyTC[List]"
          testDecomposeSummonName[Option[String]] <==> "MyTC[Option]"
          testDecomposeSummonName[Vector[Int]] <==> "<no instance found>"
          testDecomposeSummonName[Int] <==> "<not an applied type>"
        }

        test(
          "CtorK1 applied to a discovered Ctor1, where the CtorK1 itself was discovered from an untyped constructor"
        ) {
          testCtorK1FromDiscoveredParts[List[Int]] <==> Data.map(
            "appliedSameCtorAsAlg" -> Data(true),
            "memberCtorMatches" -> Data(true)
          )
          testCtorK1FromDiscoveredParts[Int] <==> Data.map("error" -> Data("not an applied type"))
        }

        group("on singleton types of stable references (x.type) - same results as for the widened type") {
          import TypesFixtures.{
            testDecomposesTo,
            testSameTypeConstructorAndReapply,
            testTypeConstructorPrimitives,
            testTypeConstructorPrimitivesOfExpr
          }
          import examples.kinds.{singletons, Db, Eff, HigherKinded1, Res}

          test("Resource-like Res[F[_], A]") {
            val expected = Data.map(
              "decompose1RebuildsExpected" -> Data("<none>"),
              "decompose2RebuildsExpected" -> Data(true),
              "typeConstructorAndArgumentsRebuildExpected" -> Data(true),
              "hasSameTypeConstructor" -> Data(true)
            )
            testDecomposesTo[Res[Eff, Db], Res[Eff, Db]] <==> expected
            testDecomposesTo[singletons.res.type, Res[Eff, Db]] <==> expected
            // Scala 3 prints the higher-kinded argument `Eff` eta-expanded, so compare with the declared type's results.
            testTypeConstructorPrimitives[singletons.res.type] <==> testTypeConstructorPrimitives[Res[Eff, Db]]
          }

          test("Option[Int] (also through a singleton of a singleton)") {
            val expected = Data.map(
              "typeConstructor" -> Data("scala.Option"),
              "typeArguments" -> Data.list(Data("scala.Int")),
              "Type.typeArguments" -> Data.list(Data("scala.Int")),
              "decompose1" -> Data.list(Data("scala.Option"), Data("scala.Int")),
              "decompose2" -> Data("<none>"),
              "sameCtorAsOption" -> Data(true),
              "sameCtorAsEither" -> Data(false),
              "Ctor1.of[Option].unapply" -> Data("scala.Int"),
              "Ctor2.of[Either].unapply" -> Data("<none>"),
              "CtorK1.of[HigherKinded1].unapply" -> Data("<none>")
            )
            testTypeConstructorPrimitives[Option[Int]] <==> expected
            testTypeConstructorPrimitives[singletons.opt.type] <==> expected
            testTypeConstructorPrimitives[singletons.optAlias.type] <==> expected
          }

          test("Either[String, Int]") {
            val expected = Data.map(
              "typeConstructor" -> Data("scala.util.Either"),
              "typeArguments" -> Data.list(Data("java.lang.String"), Data("scala.Int")),
              "Type.typeArguments" -> Data.list(Data("java.lang.String"), Data("scala.Int")),
              "decompose1" -> Data("<none>"),
              "decompose2" -> Data.list(Data("scala.util.Either"), Data("java.lang.String"), Data("scala.Int")),
              "sameCtorAsOption" -> Data(false),
              "sameCtorAsEither" -> Data(true),
              "Ctor1.of[Option].unapply" -> Data("<none>"),
              "Ctor2.of[Either].unapply" -> Data.list(Data("java.lang.String"), Data("scala.Int")),
              "CtorK1.of[HigherKinded1].unapply" -> Data("<none>")
            )
            testTypeConstructorPrimitives[Either[String, Int]] <==> expected
            testTypeConstructorPrimitives[singletons.either.type] <==> expected
          }

          test("a declared alias (StringMap[Int]) is dealiased after widening") {
            val expected = Data.map(
              "typeConstructor" -> Data("scala.collection.immutable.Map"),
              "typeArguments" -> Data.list(Data("java.lang.String"), Data("scala.Int")),
              "Type.typeArguments" -> Data.list(Data("java.lang.String"), Data("scala.Int")),
              "decompose1" -> Data("<none>"),
              "decompose2" -> Data.list(
                Data("scala.collection.immutable.Map"),
                Data("java.lang.String"),
                Data("scala.Int")
              ),
              "sameCtorAsOption" -> Data(false),
              "sameCtorAsEither" -> Data(false),
              "Ctor1.of[Option].unapply" -> Data("<none>"),
              "Ctor2.of[Either].unapply" -> Data("<none>"),
              "CtorK1.of[HigherKinded1].unapply" -> Data("<none>")
            )
            testTypeConstructorPrimitives[singletons.strMap.type] <==> expected
          }

          test("HigherKinded1[Option]") {
            val expected = Data.map(
              "decompose1RebuildsExpected" -> Data(true),
              "decompose2RebuildsExpected" -> Data("<none>"),
              "typeConstructorAndArgumentsRebuildExpected" -> Data(true),
              "hasSameTypeConstructor" -> Data(true)
            )
            testDecomposesTo[HigherKinded1[Option], HigherKinded1[Option]] <==> expected
            testDecomposesTo[singletons.hk.type, HigherKinded1[Option]] <==> expected
            // Scala 3 prints the higher-kinded argument `Option` eta-expanded, so compare with the declared type's results.
            testTypeConstructorPrimitives[singletons.hk.type] <==> testTypeConstructorPrimitives[HigherKinded1[Option]]
          }

          test("a singleton of a non-applied type (String) is not decomposable") {
            val expected = Data.map(
              "typeConstructor" -> Data("java.lang.String"),
              "typeArguments" -> Data.list(),
              "Type.typeArguments" -> Data.list(),
              "decompose1" -> Data("<none>"),
              "decompose2" -> Data("<none>"),
              "sameCtorAsOption" -> Data(false),
              "sameCtorAsEither" -> Data(false),
              "Ctor1.of[Option].unapply" -> Data("<none>"),
              "Ctor2.of[Either].unapply" -> Data("<none>"),
              "CtorK1.of[HigherKinded1].unapply" -> Data("<none>")
            )
            testTypeConstructorPrimitives[String] <==> expected
            testTypeConstructorPrimitives[singletons.str.type] <==> expected
          }

          test("a literal constant type decomposes like its widened type") {
            val expected = Data.map(
              "typeConstructor" -> Data("scala.Int"),
              "typeArguments" -> Data.list(),
              "Type.typeArguments" -> Data.list(),
              "decompose1" -> Data("<none>"),
              "decompose2" -> Data("<none>"),
              "sameCtorAsOption" -> Data(false),
              "sameCtorAsEither" -> Data(false),
              "Ctor1.of[Option].unapply" -> Data("<none>"),
              "Ctor2.of[Either].unapply" -> Data("<none>"),
              "CtorK1.of[HigherKinded1].unapply" -> Data("<none>")
            )
            testTypeConstructorPrimitives[Int] <==> expected
            testTypeConstructorPrimitives[1] <==> expected
          }

          test("static type of an argument expression that is a plain reference (Expr.typeOf)") {
            // On Scala 3 `Expr.typeOf(x)` is the singleton `x.type`, on Scala 2 it is already widened - both must agree
            // with the declared type (whose results are asserted explicitly in the tests above).
            testTypeConstructorPrimitivesOfExpr(singletons.res) <==> testTypeConstructorPrimitives[Res[Eff, Db]]
            testTypeConstructorPrimitivesOfExpr(singletons.opt) <==> testTypeConstructorPrimitives[Option[Int]]
            testTypeConstructorPrimitivesOfExpr(singletons.either) <==> testTypeConstructorPrimitives[
              Either[String, Int]
            ]
            testTypeConstructorPrimitivesOfExpr(singletons.hk) <==> testTypeConstructorPrimitives[HigherKinded1[Option]]
            testTypeConstructorPrimitivesOfExpr(singletons.str) <==> testTypeConstructorPrimitives[String]
          }

          test("hasSameTypeConstructor and applyTypeArgs see through singletons") {
            testSameTypeConstructorAndReapply[singletons.str.type, String] <==> Data.map(
              "hasSameTypeConstructor" -> Data(true),
              "reappliedWithArgsOfB" -> Data("java.lang.String")
            )
            testDecomposesTo[singletons.res.type, Res[Eff, Any]] <==> Data.map(
              "decompose1RebuildsExpected" -> Data("<none>"),
              "decompose2RebuildsExpected" -> Data(false),
              "typeConstructorAndArgumentsRebuildExpected" -> Data(false),
              "hasSameTypeConstructor" -> Data(true)
            )
            testSameTypeConstructorAndReapply[singletons.opt.type, Option[String]] <==> Data.map(
              "hasSameTypeConstructor" -> Data(true),
              "reappliedWithArgsOfB" -> Data("scala.Option[java.lang.String]")
            )
            testSameTypeConstructorAndReapply[singletons.list.type, Option[String]] <==> Data.map(
              "hasSameTypeConstructor" -> Data(false),
              "reappliedWithArgsOfB" -> Data("scala.collection.immutable.List[java.lang.String]")
            )
          }
        }
      }
    }

    group("methods: Type.{isFunction, isContextFunction, functionComponents, contextFunctionComponents}") {
      import TypesFixtures.testFunctionType
      import examples.kinds.{functions, IntPredicate}

      def function(params: List[String], result: String, ctor2Function1: Data = Data("<none>")): Data = Data.map(
        "isFunction" -> Data(true),
        "isContextFunction" -> Data(false),
        "functionComponents" -> Data.map("params" -> Data.list(params.map(Data(_))*), "result" -> Data(result)),
        "contextFunctionComponents" -> Data("<none>"),
        "Ctor2.of[Function1].unapply" -> ctor2Function1
      )
      val notAFunction = Data.map(
        "isFunction" -> Data(false),
        "isContextFunction" -> Data(false),
        "functionComponents" -> Data("<none>"),
        "contextFunctionComponents" -> Data("<none>"),
        "Ctor2.of[Function1].unapply" -> Data("<none>")
      )
      val intToString = function(
        List("scala.Int"),
        "java.lang.String",
        Data.list(Data("scala.Int"), Data("java.lang.String"))
      )

      test("function types of different arities") {
        testFunctionType[() => Int] <==> function(Nil, "scala.Int")
        testFunctionType[Int => String] <==> intToString
        testFunctionType[(Int, String) => Boolean] <==> function(List("scala.Int", "java.lang.String"), "scala.Boolean")
      }

      test("a class extending a function type (not headed by FunctionN)") {
        val intToBoolean = Data.list(Data("scala.Int"), Data("scala.Boolean"))
        testFunctionType[IntPredicate] <==> function(List("scala.Int"), "scala.Boolean", intToBoolean)
        testFunctionType[PartialFunction[Int, String]] <==> intToString
      }

      test("an alias and a singleton type of a function value") {
        testFunctionType[functions.IntToString] <==> intToString
        testFunctionType[functions.f.type] <==> intToString
      }

      test("non-function types") {
        testFunctionType[String] <==> notAFunction
        testFunctionType[Option[Int]] <==> notAFunction
        testFunctionType[(Int, String)] <==> notAFunction
      }
    }

    group("methods: Type.pseudoCompanionObject") {
      import TypesFixtures.{testPseudoCompanionObject, testPseudoCompanionObjectValue}
      import examples.newtypes

      def pseudo(obj: String, newtypeArg: String = "<none>"): Data =
        Data.map("object" -> Data(obj), "Newtype[_] argument" -> Data(newtypeArg))

      test("a newtype whose type member is declared in the object's generic parent (neotype, zio-prelude)") {
        val userName = pseudo("hearth.examples.newtypes.UserName.type", "java.lang.String")
        testPseudoCompanionObject[newtypes.UserName] <==> userName
        testPseudoCompanionObject[newtypes.UserName.Type] <==> userName
        testPseudoCompanionObject[newtypes.Login] <==> userName
        testPseudoCompanionObjectValue[newtypes.UserName] ==> newtypes.UserName
        testPseudoCompanionObjectValue[newtypes.Login] ==> newtypes.UserName
      }

      test("a newtype whose type member is declared in the object itself (estatico/scala-newtype)") {
        testPseudoCompanionObject[newtypes.Age] <==> pseudo("hearth.examples.newtypes.Age.type")
        testPseudoCompanionObject[newtypes.Tagged[Int]] <==> pseudo("hearth.examples.newtypes.Tagged.type")
        testPseudoCompanionObjectValue[newtypes.Age] ==> newtypes.Age
        testPseudoCompanionObjectValue[newtypes.Tagged[Int]] ==> newtypes.Tagged
      }

      test("a class with a companion gives the companion") {
        testPseudoCompanionObject[newtypes.Real] <==> pseudo("hearth.examples.newtypes.Real.type")
        testPseudoCompanionObjectValue[newtypes.Real] ==> newtypes.Real
      }

      test("no object stands for the type") {
        testPseudoCompanionObject[newtypes.Plain] <==> Data("<none>")
        testPseudoCompanionObject[newtypes.hasMember.T] <==> Data("<none>")
        testPseudoCompanionObjectValue[newtypes.hasMember.T] ==> null
      }
    }

    group("Type.CtorN apply/unapply keep the type arguments in the order of the constructor's own parameters") {
      import TypesFixtures.{testCtor1ArgumentOrder, testCtor2ArgumentOrder, testCtor3ArgumentOrder}
      import examples.kinds.*

      test("an alias swapping its parameters") {
        testCtor2ArgumentOrder[Alias.Swapped2, Arity2[String, Int]] <==> Data.map(
          "applied" -> Data("hearth.examples.kinds.Arity2[java.lang.String, scala.Int]"),
          "unapplied" -> Data.list(Data("scala.Int"), Data("java.lang.String"))
        )
        testCtor2ArgumentOrder[Alias.Swapped2, Arity2[Int, String]] <==> Data.map(
          "applied" -> Data("hearth.examples.kinds.Arity2[java.lang.String, scala.Int]"),
          "unapplied" -> Data.list(Data("java.lang.String"), Data("scala.Int"))
        )
      }

      test("an alias rotating its parameters") {
        testCtor3ArgumentOrder[Alias.Rotated3, Arity3[Boolean, Int, String]] <==> Data.map(
          "applied" -> Data("hearth.examples.kinds.Arity3[scala.Boolean, scala.Int, java.lang.String]"),
          "unapplied" -> Data.list(Data("scala.Int"), Data("java.lang.String"), Data("scala.Boolean"))
        )
      }

      test("an alias using its parameter twice matches only when both positions agree") {
        testCtor1ArgumentOrder[Alias.Duplicated1, Arity2[Long, Long]] <==> Data.map(
          "applied" -> Data("hearth.examples.kinds.Arity2[scala.Int, scala.Int]"),
          "unapplied" -> Data.list(Data("scala.Long"))
        )
        testCtor1ArgumentOrder[Alias.Duplicated1, Arity2[Int, String]] <==> Data.map(
          "applied" -> Data("hearth.examples.kinds.Arity2[scala.Int, scala.Int]"),
          "unapplied" -> Data("<none>")
        )
      }

      test("an alias fixing one argument matches only that argument") {
        testCtor1ArgumentOrder[Alias.FixedFront1, Arity2[Unit, Long]] <==> Data.map(
          "applied" -> Data("hearth.examples.kinds.Arity2[scala.Unit, scala.Int]"),
          "unapplied" -> Data.list(Data("scala.Long"))
        )
        testCtor1ArgumentOrder[Alias.FixedFront1, Arity2[Int, Long]] <==> Data.map(
          "applied" -> Data("hearth.examples.kinds.Arity2[scala.Unit, scala.Int]"),
          "unapplied" -> Data("<none>")
        )
      }

      test("literal type arguments are matched and extracted as written") {
        testCtor1ArgumentOrder[Alias.LiteralFront1, Arity2[1, Long]] <==> Data.map(
          "applied" -> Data("hearth.examples.kinds.Arity2[1, scala.Int]"),
          "unapplied" -> Data.list(Data("scala.Long"))
        )
        testCtor1ArgumentOrder[Alias.LiteralFront1, Arity2[2, Long]] <==> Data.map(
          "applied" -> Data("hearth.examples.kinds.Arity2[1, scala.Int]"),
          "unapplied" -> Data("<none>")
        )
        testCtor2ArgumentOrder[Alias.Swapped2, Arity2["a", Int]] <==> Data.map(
          "applied" -> Data("hearth.examples.kinds.Arity2[java.lang.String, scala.Int]"),
          "unapplied" -> Data.list(Data("scala.Int"), Data("\"a\""))
        )
      }

      test("an alias ignoring its parameter cannot recover it") {
        testCtor1ArgumentOrder[Alias.Extra1, Unit] <==> Data.map(
          "applied" -> Data("scala.Unit"),
          "unapplied" -> Data("<none>")
        )
      }

      test("Expr.quote applying an alias fixing one argument") {
        TypesFixtures.testQuoteApplyingCtor1OfOwnTypeParameter[Alias.FixedFront1] <==> "applied 0"
      }

      test("an alias reversing 22 parameters") {
        TypesFixtures.testReversed22ArgumentOrder <==> Data.list(
          (Seq(
            "scala.Int",
            "java.lang.String",
            "scala.Boolean",
            "scala.Long",
            "scala.Double",
            "scala.Char",
            "scala.Short",
            "scala.Byte",
            "scala.Float",
            "scala.Unit"
          ) ++ (11 to 22).map(i => s"hearth.examples.kinds.Distinct$i")).map(Data(_))*
        )
      }
    }

    group("Type.Ctor1.of / Type.CtorK1.of on the macro's own type parameter") {
      import TypesFixtures.{testCtor1OfOwnTypeParameter, testCtor2OfOwnTypeParameter, testCtorK1OfOwnTypeParameter}

      // On Scala 2 the bridges take an implicit `WeakTypeTag[F[Any]]` (a macro cannot take a `WeakTypeTag[F[_]]`), whose
      // type constructor `Type.CtorN.of[F]` uses - on Scala 3 they take a `Type[F]`.

      test("Type.Ctor1.of[F] is the constructor the macro was called with") {
        testCtor1OfOwnTypeParameter[List] <==> "scala.collection.immutable.List[scala.Int]"
        testCtor1OfOwnTypeParameter[examples.kinds.Box] <==> "hearth.examples.kinds.Box[scala.Int]"
        testCtor2OfOwnTypeParameter[Either] <==> "scala.util.Either[scala.Int, java.lang.String]"
      }

      test("an alias constructor keeps its own arity (it is not dealiased to the aliased constructor)") {
        testCtor1OfOwnTypeParameter[examples.kinds.Alias.FixedFront1] <==>
          "hearth.examples.kinds.Arity2[scala.Unit, scala.Int]"
      }

      test("Type.CtorK1.of[Alg] is the constructor the macro was called with") {
        testCtorK1OfOwnTypeParameter[examples.kinds.HigherKinded1] <==>
          "hearth.examples.kinds.HigherKinded1[scala.Option]"
      }

      test("Expr.quote using Alg as a type argument keeps an alias fixing an extra type parameter") {
        import TypesFixtures.testQuoteWithCtorK1OfOwnTypeParameter
        testQuoteWithCtorK1OfOwnTypeParameter[examples.kinds.HigherKinded1] <==> "constructed"
        testQuoteWithCtorK1OfOwnTypeParameter[examples.kinds.Alias.HigherKindedFixedExtra] <==> "constructed"
      }

      test("Expr.quote applying Alg to a witness constructor keeps an alias fixing an extra type parameter") {
        import TypesFixtures.testQuoteApplyingCtorK1OfOwnTypeParameter
        testQuoteApplyingCtorK1OfOwnTypeParameter[examples.kinds.HigherKinded1] <==> "applied"
        testQuoteApplyingCtorK1OfOwnTypeParameter[examples.kinds.Alias.HigherKindedFixedExtra] <==> "applied"
      }

      test("Type.CtorK1.of[Alg] of an alias fixing an extra type parameter keeps the fixed argument") {
        testCtorK1OfOwnTypeParameter[examples.kinds.Alias.HigherKindedFixedExtra] <==>
          "hearth.examples.kinds.HigherKindedWithExtra[scala.Option, java.lang.String]"
      }
    }

    group("type Type.Lazy") {

      test("Type.Lazy first touched inside an Expr.splice stays usable outside that splice") {
        import TypesFixtures.testLazyTypeScopeSafety

        testLazyTypeScopeSafety <==> Data.map(
          "inner" -> Data("java.lang.String!"),
          "outer" -> Data("java.lang.String")
        )
      }
    }

    group("type TypeCodec") {

      test(
        "methods TypeCodec.{toType, fromType} should allow converting between types and values for types supporting bidirectional transformation"
      ) {
        import TypesFixtures.testBidirectionalCodecs

        testBidirectionalCodecs <==> Data.map(
          "null" -> Data.map(
            "encoded" -> Data("null"),
            "decoded" -> Data("null")
          ),
          "unit" -> Data.map(
            "encoded" -> Data("()"),
            "decoded" -> Data("()")
          ),
          "boolean" -> Data.map(
            "encoded" -> Data("true"),
            "decoded" -> Data("true")
          ),
          "byte" -> Data.map(
            "encoded" -> Data("1"),
            "decoded" -> Data("1")
          ),
          "short" -> Data.map(
            "encoded" -> Data("1"),
            "decoded" -> Data("1")
          ),
          "int" -> Data.map(
            "encoded" -> Data("1"),
            "decoded" -> Data("1")
          ),
          "long" -> Data.map(
            "encoded" -> Data("1L"),
            "decoded" -> Data("1")
          ),
          "float" -> Data.map(
            "encoded" -> Data("1.0f"),
            "decoded" -> Data("1.0")
          ),
          "double" -> Data.map(
            "encoded" -> Data("1.0"),
            "decoded" -> Data("1.0")
          ),
          "char" -> Data.map(
            "encoded" -> Data("'a'"),
            "decoded" -> Data("a")
          ),
          "string" -> Data.map(
            "encoded" -> Data("\"a\""),
            "decoded" -> Data("a")
          ),
          "module" -> Data.map(
            "encoded" -> Data("scala.Predef.type"),
            "decoded" -> Data("scala.Predef$")
          ),
          "Tuple1(1)" -> Data.map(
            "encoded" -> Data("scala.Tuple1[1]"),
            "decoded" -> Data("(1)")
          ),
          "(1, a)" -> Data.map(
            "encoded" -> Data("scala.Tuple2[1, \"a\"]"),
            "decoded" -> Data("(1,a)")
          ),
          "(1, a, true)" -> Data.map(
            "encoded" -> Data("scala.Tuple3[1, \"a\", true]"),
            "decoded" -> Data("(1,a,true)")
          ),
          "(1, a, true, 2L)" -> Data.map(
            "encoded" -> Data("scala.Tuple4[1, \"a\", true, 2L]"),
            "decoded" -> Data("(1,a,true,2)")
          ),
          "(1, a, true, 2L, 3)" -> Data.map(
            "encoded" -> Data("scala.Tuple5[1, \"a\", true, 2L, 3]"),
            "decoded" -> Data("(1,a,true,2,3)")
          ),
          "(1, a, true, 2L, 3, b)" -> Data.map(
            "encoded" -> Data("scala.Tuple6[1, \"a\", true, 2L, 3, \"b\"]"),
            "decoded" -> Data("(1,a,true,2,3,b)")
          ),
          "(1, a, true, 2L, 3, b, false)" -> Data.map(
            "encoded" -> Data("scala.Tuple7[1, \"a\", true, 2L, 3, \"b\", false]"),
            "decoded" -> Data("(1,a,true,2,3,b,false)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L)" -> Data.map(
            "encoded" -> Data("scala.Tuple8[1, \"a\", true, 2L, 3, \"b\", false, 4L]"),
            "decoded" -> Data("(1,a,true,2,3,b,false,4)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5)" -> Data.map(
            "encoded" -> Data("scala.Tuple9[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5]"),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c)" -> Data.map(
            "encoded" -> Data("scala.Tuple10[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\"]"),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c, true)" -> Data.map(
            "encoded" -> Data("scala.Tuple11[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\", true]"),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c,true)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c, true, 6L)" -> Data.map(
            "encoded" -> Data("scala.Tuple12[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\", true, 6L]"),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c,true,6)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c, true, 6L, 7)" -> Data.map(
            "encoded" -> Data("scala.Tuple13[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\", true, 6L, 7]"),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c,true,6,7)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c, true, 6L, 7, d)" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple14[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\", true, 6L, 7, \"d\"]"
            ),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c,true,6,7,d)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c, true, 6L, 7, d, false)" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple15[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\", true, 6L, 7, \"d\", false]"
            ),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c,true,6,7,d,false)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c, true, 6L, 7, d, false, 8L)" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple16[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\", true, 6L, 7, \"d\", false, 8L]"
            ),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c,true,6,7,d,false,8)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c, true, 6L, 7, d, false, 8L, 9)" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple17[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\", true, 6L, 7, \"d\", false, 8L, 9]"
            ),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c,true,6,7,d,false,8,9)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c, true, 6L, 7, d, false, 8L, 9, e)" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple18[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\", true, 6L, 7, \"d\", false, 8L, 9, \"e\"]"
            ),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c,true,6,7,d,false,8,9,e)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c, true, 6L, 7, d, false, 8L, 9, e, true)" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple19[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\", true, 6L, 7, \"d\", false, 8L, 9, \"e\", true]"
            ),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c,true,6,7,d,false,8,9,e,true)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c, true, 6L, 7, d, false, 8L, 9, e, true, 10L)" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple20[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\", true, 6L, 7, \"d\", false, 8L, 9, \"e\", true, 10L]"
            ),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c,true,6,7,d,false,8,9,e,true,10)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c, true, 6L, 7, d, false, 8L, 9, e, true, 10L, 11)" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple21[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\", true, 6L, 7, \"d\", false, 8L, 9, \"e\", true, 10L, 11]"
            ),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c,true,6,7,d,false,8,9,e,true,10,11)")
          ),
          "(1, a, true, 2L, 3, b, false, 4L, 5, c, true, 6L, 7, d, false, 8L, 9, e, true, 10L, 11, f)" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple22[1, \"a\", true, 2L, 3, \"b\", false, 4L, 5, \"c\", true, 6L, 7, \"d\", false, 8L, 9, \"e\", true, 10L, 11, \"f\"]"
            ),
            "decoded" -> Data("(1,a,true,2,3,b,false,4,5,c,true,6,7,d,false,8,9,e,true,10,11,f)")
          ),
          "Some(1)" -> Data.map(
            "encoded" -> Data("scala.Some[1]"),
            "decoded" -> Data("Some(1)")
          ),
          "None" -> Data.map(
            "encoded" -> Data("scala.None.type"),
            "decoded" -> Data("None")
          ),
          "Left(1)" -> Data.map(
            "encoded" -> Data("scala.util.Left[1, java.lang.String]"),
            "decoded" -> Data("Left(1)")
          ),
          "Right(a)" -> Data.map(
            "encoded" -> Data("scala.util.Right[scala.Int, \"a\"]"),
            "decoded" -> Data("Right(a)")
          ),
          "Nil" -> Data.map(
            "encoded" -> Data("scala.Nil.type"),
            "decoded" -> Data("List()")
          ),
          "Class[Int]" -> Data.map(
            "encoded" -> Data("java.lang.Class[scala.Int]"),
            "decoded" -> Data("int")
          ),
          "ClassTag[Int]" -> Data.map(
            "encoded" -> Data("scala.reflect.ClassTag[scala.Int]"),
            "decoded" -> Data("Int")
          )
        )
      }

      test(
        "methods TypeCodec.fromType should decode Nil.type as Seq and List"
      ) {
        import TypesFixtures.testNilAsCollectionCodecs

        testNilAsCollectionCodecs <==> Data.map(
          "Seq[Int]" -> Data("true"),
          "List[Int]" -> Data("true")
        )
      }

      test(
        "methods TypeCodec.{toType, fromType} should allow converting between types and values for types supporting one-way transformation"
      ) {
        import TypesFixtures.testOneWayCodecs

        testOneWayCodecs <==> Data.map(
          """Array["a"]""" -> Data.map(
            "encoded" -> Data("scala.Array[\"a\"]")
          ),
          """Seq["a"]""" -> Data.map(
            "encoded" -> Data("scala.collection.immutable.Seq[\"a\"]")
          ),
          """List["a"]""" -> Data.map(
            "encoded" -> Data("scala.collection.immutable.List[\"a\"]")
          ),
          "Nil" -> Data.map(
            "encoded" -> Data("scala.Nil.type")
          ),
          """Vector["a"]""" -> Data.map(
            "encoded" -> Data("scala.collection.immutable.Vector[\"a\"]")
          ),
          """Map["a", "b"]""" -> Data.map(
            "encoded" -> Data("scala.collection.immutable.Map[\"a\", \"b\"]")
          ),
          """Set["a"]""" -> Data.map(
            "encoded" -> Data("scala.collection.immutable.Set[\"a\"]")
          ),
          """Option["a"]""" -> Data.map(
            "encoded" -> Data("scala.Some[\"a\"]")
          ),
          """Some["a"]""" -> Data.map(
            "encoded" -> Data("scala.Some[\"a\"]")
          ),
          "None" -> Data.map(
            "encoded" -> Data("scala.None.type")
          ),
          """Either["a", "b"]""" -> Data.map(
            "encoded" -> Data("scala.util.Left[\"a\", \"b\"]")
          ),
          """Left["a", "b"]""" -> Data.map(
            "encoded" -> Data("scala.util.Left[\"a\", \"b\"]")
          ),
          """Right["a", "b"]""" -> Data.map(
            "encoded" -> Data("scala.util.Right[\"a\", \"b\"]")
          ),
          """Class["a"]""" -> Data.map(
            "encoded" -> Data("java.lang.Class[\"a\"]")
          ),
          """ClassTag["a"]""" -> Data.map(
            "encoded" -> Data("scala.reflect.ClassTag[\"a\"]")
          ),
          """Tuple1["a"]""" -> Data.map(
            "encoded" -> Data("scala.Tuple1[\"a\"]")
          ),
          """("a", "b")""" -> Data.map(
            "encoded" -> Data("scala.Tuple2[\"a\", \"b\"]")
          ),
          """("a", "b", "a")""" -> Data.map(
            "encoded" -> Data("scala.Tuple3[\"a\", \"b\", \"a\"]")
          ),
          """("a", "b", "a", "b")""" -> Data.map(
            "encoded" -> Data("scala.Tuple4[\"a\", \"b\", \"a\", \"b\"]")
          ),
          """("a", "b", "a", "b", "a")""" -> Data.map(
            "encoded" -> Data("scala.Tuple5[\"a\", \"b\", \"a\", \"b\", \"a\"]")
          ),
          """("a", "b", "a", "b", "a", "b")""" -> Data.map(
            "encoded" -> Data("scala.Tuple6[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\"]")
          ),
          """("a", "b", "a", "b", "a", "b", "a")""" -> Data.map(
            "encoded" -> Data("scala.Tuple7[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\"]")
          ),
          """("a", "b", "a", "b", "a", "b", "a", "b")""" -> Data.map(
            "encoded" -> Data("scala.Tuple8[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\"]")
          ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a")""" -> Data.map(
            "encoded" -> Data("scala.Tuple9[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\"]")
          ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b")""" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple10[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\"]"
            )
          ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a")""" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple11[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\"]"
            )
          ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b")""" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple12[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\"]"
            )
          ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a")""" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple13[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\"]"
            )
          ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b")""" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple14[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\"]"
            )
          ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a")""" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple15[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\"]"
            )
          ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b")""" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple16[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\"]"
            )
          ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a")""" -> Data.map(
            "encoded" -> Data(
              "scala.Tuple17[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\"]"
            )
          ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b")""" -> Data
            .map(
              "encoded" -> Data(
                "scala.Tuple18[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\"]"
              )
            ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a")""" -> Data
            .map(
              "encoded" -> Data(
                "scala.Tuple19[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\"]"
              )
            ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b")""" -> Data
            .map(
              "encoded" -> Data(
                "scala.Tuple20[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\"]"
              )
            ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a")""" -> Data
            .map(
              "encoded" -> Data(
                "scala.Tuple21[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\"]"
              )
            ),
          """("a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b", "a", "b")""" -> Data
            .map(
              "encoded" -> Data(
                "scala.Tuple22[\"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\", \"a\", \"b\"]"
              )
            )
        )
      }
    }
  }

  group("trait typed.Types: edge cases of documented contracts") {
    import examples.typesedge
    import examples.typesedge.aliases

    group("methods: Type.{isPrimitive, isArray, isJvmBuiltIn, isInJavaLangPackage, isTypeSystemSpecial, isTuple}") {
      import TypesFixtures.testBuiltInPredicates

      def predicates(
          isPrimitive: Boolean = false,
          isArray: Boolean = false,
          isJvmBuiltIn: Boolean = false,
          isInJavaLangPackage: Boolean = false,
          isTypeSystemSpecial: Boolean = false,
          isTuple: Boolean = false,
          inPrimitiveTypes: Boolean = false,
          inJvmBuiltInTypes: Boolean = false,
          inTypeSystemSpecialTypes: Boolean = false
      ): Data = Data.map(
        "Type.isPrimitive" -> Data(isPrimitive),
        "Type.isArray" -> Data(isArray),
        "Type.isJvmBuiltIn" -> Data(isJvmBuiltIn),
        "Type.isInJavaLangPackage" -> Data(isInJavaLangPackage),
        "Type.isTypeSystemSpecial" -> Data(isTypeSystemSpecial),
        "Type.isTuple" -> Data(isTuple),
        "in Type.primitiveTypes" -> Data(inPrimitiveTypes),
        "in Type.jvmBuiltInTypes" -> Data(inJvmBuiltInTypes),
        "in Type.typeSystemSpecialTypes" -> Data(inTypeSystemSpecialTypes)
      )

      test("primitives are listed in primitiveTypes and jvmBuiltInTypes") {
        testBuiltInPredicates[Int] <==> predicates(
          isPrimitive = true,
          isJvmBuiltIn = true,
          inPrimitiveTypes = true,
          inJvmBuiltInTypes = true
        )
        testBuiltInPredicates[Char] <==> predicates(
          isPrimitive = true,
          isJvmBuiltIn = true,
          inPrimitiveTypes = true,
          inJvmBuiltInTypes = true
        )
      }

      test("Unit is primitive but absent from primitiveTypes, while present in jvmBuiltInTypes") {
        testBuiltInPredicates[Unit] <==> predicates(isPrimitive = true, isJvmBuiltIn = true, inJvmBuiltInTypes = true)
      }

      test("String is built-in, listed in jvmBuiltInTypes and in the java.lang package") {
        testBuiltInPredicates[String] <==> predicates(
          isJvmBuiltIn = true,
          isInJavaLangPackage = true,
          inJvmBuiltInTypes = true
        )
      }

      test("java.lang.Integer is built-in and in the java.lang package, although not listed in jvmBuiltInTypes") {
        testBuiltInPredicates[java.lang.Integer] <==> predicates(isJvmBuiltIn = true, isInJavaLangPackage = true)
      }

      test("java.lang.StringBuilder is built-in and in the java.lang package, although not listed in jvmBuiltInTypes") {
        testBuiltInPredicates[java.lang.StringBuilder] <==> predicates(isJvmBuiltIn = true, isInJavaLangPackage = true)
      }

      test("an applied java.lang.Class is built-in and in the java.lang package") {
        testBuiltInPredicates[java.lang.Class[String]] <==> predicates(isJvmBuiltIn = true, isInJavaLangPackage = true)
      }

      test("arrays of any element type are built-in") {
        testBuiltInPredicates[Array[String]] <==> predicates(isArray = true, isJvmBuiltIn = true)
        testBuiltInPredicates[Array[typesedge.FinalCaseClass]] <==> predicates(isArray = true, isJvmBuiltIn = true)
      }

      test("Any and AnyVal are type-system special") {
        testBuiltInPredicates[Any] <==> predicates(isTypeSystemSpecial = true, inTypeSystemSpecialTypes = true)
        testBuiltInPredicates[AnyVal] <==> predicates(isTypeSystemSpecial = true, inTypeSystemSpecialTypes = true)
      }

      test("AnyRef is type-system special and, being java.lang.Object, a built-in java.lang type") {
        testBuiltInPredicates[AnyRef] <==> predicates(
          isJvmBuiltIn = true,
          isInJavaLangPackage = true,
          isTypeSystemSpecial = true,
          inTypeSystemSpecialTypes = true
        )
      }

      test("Null is type-system special, not a primitive nor a JVM built-in") {
        testBuiltInPredicates[Null] <==> predicates(isTypeSystemSpecial = true, inTypeSystemSpecialTypes = true)
      }

      test("Nothing is type-system special, not a primitive nor a JVM built-in") {
        testBuiltInPredicates[Nothing] <==> predicates(isTypeSystemSpecial = true, inTypeSystemSpecialTypes = true)
      }

      test("TupleN types are tuples, other applied types are not") {
        testBuiltInPredicates[Tuple1[Int]] <==> predicates(isTuple = true)
        testBuiltInPredicates[(Int, String)] <==> predicates(isTuple = true)
        testBuiltInPredicates[(Int, String, Boolean, Long, Int, String, Boolean, Long, Int, String, Boolean)] <==>
          predicates(isTuple = true)
        testBuiltInPredicates[List[Int]] <==> predicates()
        testBuiltInPredicates[typesedge.FinalCaseClass] <==> predicates()
      }
    }

    group("methods: Type.{isAbstract, isFinal, isClass, isSealed, isObject, isCase, ...} on more class shapes") {
      import TypesFixtures.testFlags

      def flags(overrides: (String, Boolean)*): Data = {
        val defaults = List(
          "Type.isPrimitive" -> false,
          "Type.isArray" -> false,
          "Type.isIArray" -> false,
          "Type.isJvmBuiltIn" -> false,
          "Type.isAbstract" -> false,
          "Type.isFinal" -> false,
          "Type.isClass" -> true,
          "Type.isTypeSystemSpecial" -> false,
          "Type.isOpaqueType" -> false,
          "Type.isTuple" -> false,
          "Type.isNamedTuple" -> false,
          "Type.isUnionType" -> false,
          "Type.notJvmBuiltInClass" -> true,
          "Type.isPlainOldJavaObject" -> false,
          "Type.isJavaBean" -> false,
          "Type.isSealed" -> false,
          "Type.isJavaEnum" -> false,
          "Type.isJavaEnumValue" -> false,
          "Type.isEnumeration" -> false,
          "Type.isCase" -> false,
          "Type.isObject" -> false,
          "Type.isVal" -> false,
          "Type.isCaseClass" -> false,
          "Type.isCaseObject" -> false,
          "Type.isCaseVal" -> false,
          "Type.isAvailable(Everywhere)" -> true,
          "Type.isAvailable(AtCallSite)" -> true
        )
        val overridden = overrides.toMap
        Data.map(defaults.map { case (name, default) => name -> Data(overridden.getOrElse(name, default)) }*)
      }

      test("a plain object is a final, non-case object") {
        testFlags[typesedge.PlainObject.type] <==> flags(
          "Type.isFinal" -> true,
          "Type.isObject" -> true,
          "Type.isPlainOldJavaObject" -> true
        )
      }

      test("a top-level case object is a case object but not a case val") {
        testFlags[typesedge.TopLevelCaseObject.type] <==> flags(
          "Type.isFinal" -> true,
          "Type.isObject" -> true,
          "Type.isPlainOldJavaObject" -> true,
          "Type.isCase" -> true,
          "Type.isCaseObject" -> true
        )
      }

      test("a sealed abstract class is abstract and sealed") {
        testFlags[typesedge.SealedBase] <==> flags("Type.isAbstract" -> true, "Type.isSealed" -> true)
      }

      test("a final case class without a nullary constructor is not a Java Bean") {
        testFlags[typesedge.FinalCaseClass] <==> flags(
          "Type.isFinal" -> true,
          "Type.isPlainOldJavaObject" -> true,
          "Type.isCase" -> true,
          "Type.isCaseClass" -> true
        )
      }

      test("a non-final class with a public nullary constructor is a Java Bean") {
        testFlags[typesedge.Leaf] <==> flags("Type.isPlainOldJavaObject" -> true, "Type.isJavaBean" -> true)
      }

      test("type aliases classify identically to the aliased types") {
        testFlags[aliases.CaseClassAlias] <==> testFlags[typesedge.FinalCaseClass]
        testFlags[aliases.TraitAlias] <==> testFlags[typesedge.Root]
        testFlags[aliases.SealedAlias] <==> testFlags[typesedge.Shape]
        testFlags[aliases.IntAlias] <==> testFlags[Int]
        testFlags[aliases.ListAlias[Int]] <==> testFlags[List[Int]]
        testFlags[aliases.Identity[typesedge.FinalCaseClass]] <==> testFlags[typesedge.FinalCaseClass]
      }
    }

    group("methods: Type.{isPlainOldJavaObject, isJavaBean(visibility)}") {
      import TypesFixtures.testJavaBeanVisibility

      def bean(isJavaBean: Boolean, everywhere: Boolean, atCallSite: Boolean): Data = Data.map(
        "Type.isPlainOldJavaObject" -> Data(true),
        "Type.isJavaBean" -> Data(isJavaBean),
        "Type.isJavaBean(Everywhere)" -> Data(everywhere),
        "Type.isJavaBean(AtCallSite)" -> Data(atCallSite)
      )

      test("a public nullary constructor makes a Java Bean everywhere") {
        testJavaBeanVisibility[typesedge.PublicBean] <==> bean(isJavaBean = true, everywhere = true, atCallSite = true)
      }

      test("a package-private nullary constructor makes a Java Bean only where it is accessible") {
        testJavaBeanVisibility[typesedge.PackagePrivateBean] <==> bean(
          isJavaBean = false,
          everywhere = false,
          atCallSite = true
        )
      }

      test("a private nullary constructor or no nullary constructor at all does not make a Java Bean") {
        testJavaBeanVisibility[typesedge.PrivateBean] <==> bean(
          isJavaBean = false,
          everywhere = false,
          atCallSite = false
        )
        testJavaBeanVisibility[typesedge.NoDefaultConstructorBean] <==> bean(
          isJavaBean = false,
          everywhere = false,
          atCallSite = false
        )
      }

      test("an object is never a Java Bean") {
        testJavaBeanVisibility[typesedge.PlainObject.type] <==> bean(
          isJavaBean = false,
          everywhere = false,
          atCallSite = false
        )
      }
    }

    group("methods: Type.{isTrait, isAbstract, parents, baseClasses} (exact lists)") {
      import TypesFixtures.testHierarchyLists

      test("a class mixing in traits lists its direct parents and its linearization (self first)") {
        testHierarchyLists[typesedge.Leaf] <==> Data.map(
          "Type.isTrait" -> Data(false),
          "Type.isAbstract" -> Data(false),
          "Type.parents" -> Data.list(
            Data("hearth.examples.typesedge.Middle"),
            Data("hearth.examples.typesedge.Generic[scala.Int]")
          ),
          "Type.baseClasses" -> Data.list(
            Data("hearth.examples.typesedge.Leaf"),
            Data("hearth.examples.typesedge.Generic[scala.Int]"),
            Data("hearth.examples.typesedge.Middle"),
            Data("hearth.examples.typesedge.Root")
          )
        )
      }

      test("a generic class lists its parents and base classes with its type arguments applied") {
        testHierarchyLists[typesedge.GenericLeaf[String]] <==> Data.map(
          "Type.isTrait" -> Data(false),
          "Type.isAbstract" -> Data(false),
          "Type.parents" -> Data.list(
            Data("hearth.examples.typesedge.Generic[scala.collection.immutable.List[java.lang.String]]")
          ),
          "Type.baseClasses" -> Data.list(
            Data("hearth.examples.typesedge.GenericLeaf[java.lang.String]"),
            Data("hearth.examples.typesedge.Generic[scala.collection.immutable.List[java.lang.String]]")
          )
        )
      }

      test("a trait extending another trait is an abstract trait with that trait as its parent") {
        testHierarchyLists[typesedge.Middle] <==> Data.map(
          "Type.isTrait" -> Data(true),
          "Type.isAbstract" -> Data(true),
          "Type.parents" -> Data.list(Data("hearth.examples.typesedge.Root")),
          "Type.baseClasses" -> Data.list(
            Data("hearth.examples.typesedge.Middle"),
            Data("hearth.examples.typesedge.Root")
          )
        )
      }

      test("an abstract class is abstract but not a trait") {
        testHierarchyLists[typesedge.AbstractBase] <==> Data.map(
          "Type.isTrait" -> Data(false),
          "Type.isAbstract" -> Data(true),
          "Type.parents" -> Data.list(),
          "Type.baseClasses" -> Data.list(Data("hearth.examples.typesedge.AbstractBase"))
        )
      }

      test("a type alias gives the hierarchy of the aliased type") {
        testHierarchyLists[aliases.TraitAlias] <==> testHierarchyLists[typesedge.Root]
      }
    }

    group("methods: Type.{directChildren, directChildrenList, exhaustiveChildren}") {
      import TypesFixtures.{testChildrenList, testExhaustiveChildren}

      test("same-named subtypes from different scopes collapse in directChildren but not in directChildrenList") {
        testChildrenList[typesedge.Clash] <==> Data.map(
          "Type.directChildren keys" -> Data.list(Data("Green")),
          "Type.directChildrenList" -> Data.list(
            Data.list(Data("Green"), Data("hearth.examples.typesedge.Clash.Green.type")),
            Data.list(Data("Green"), Data("hearth.examples.typesedge.OtherScope.Green.type"))
          )
        )
      }

      test("type parameters of subtypes are found inside of the parent's type arguments") {
        testChildrenList[hearth.examples.classesedge.IndexedByConstructor[Option[Int]]] <==> Data.map(
          "Type.directChildren keys" -> Data.list(Data("Wrapped")),
          "Type.directChildrenList" -> Data.list(
            Data.list(
              Data("Wrapped"),
              Data("hearth.examples.classesedge.IndexedByConstructor.Wrapped[scala.Option, scala.Int]")
            )
          )
        )
      }

      test("higher-kinded type parameters of subtypes are the parent's type arguments") {
        testChildrenList[hearth.examples.classesedge.HigherKindedParent[Option]] <==> Data.map(
          "Type.directChildren keys" -> Data.list(Data("A1"), Data("A2")),
          "Type.directChildrenList" -> Data.list(
            Data.list(
              Data("A1"),
              Data("hearth.examples.classesedge.HigherKindedParent.A1[scala.Option]")
            ),
            Data.list(
              Data("A2"),
              Data("hearth.examples.classesedge.HigherKindedParent.A2[scala.Option]")
            )
          )
        )
      }

      test("directChildrenList is None for non-sealed types") {
        testChildrenList[typesedge.Root] <==> Data.map(
          "Type.directChildren keys" -> Data("<no direct children>"),
          "Type.directChildrenList" -> Data("<no direct children>")
        )
      }

      test("exhaustiveChildren recurses through nested sealed traits down to the leaves") {
        val leaves = Data.map(
          "Circle" -> Data("hearth.examples.typesedge.Circle"),
          "Dot" -> Data("hearth.examples.typesedge.Dot.type"),
          "Square" -> Data("hearth.examples.typesedge.Square")
        )
        testExhaustiveChildren[typesedge.Shape] <==> leaves
        testExhaustiveChildren[aliases.SealedAlias] <==> leaves
        testExhaustiveChildren[typesedge.Round] <==> Data.map(
          "Circle" -> Data("hearth.examples.typesedge.Circle"),
          "Dot" -> Data("hearth.examples.typesedge.Dot.type")
        )
      }

      test("exhaustiveChildren of a sealed abstract class lists the subtypes declared in its companion") {
        testExhaustiveChildren[typesedge.SealedBase] <==> Data.map(
          "First" -> Data("hearth.examples.typesedge.SealedBase.First"),
          "Second" -> Data("hearth.examples.typesedge.SealedBase.Second.type")
        )
      }

      test("exhaustiveChildren is None for a sealed trait without subtypes and for non-sealed types") {
        testExhaustiveChildren[typesedge.NoChildren] <==> Data("<no exhaustive children>")
        testExhaustiveChildren[typesedge.Root] <==> Data("<no exhaustive children>")
        testExhaustiveChildren[Int] <==> Data("<no exhaustive children>")
      }
    }

    group("methods: Type.companionObject") {
      import TypesFixtures.{testCompanionObject, testCompanionObjectValue}

      test("a class, a case class and a trait with a companion give the companion") {
        testCompanionObject[typesedge.WithCompanion] <==> Data("hearth.examples.typesedge.WithCompanion.type")
        testCompanionObject[typesedge.FinalCaseClass] <==> Data("hearth.examples.typesedge.FinalCaseClass.type")
        testCompanionObject[typesedge.TraitWithCompanion] <==> Data(
          "hearth.examples.typesedge.TraitWithCompanion.type"
        )
        testCompanionObjectValue[typesedge.WithCompanion] ==> typesedge.WithCompanion
        testCompanionObjectValue[typesedge.TraitWithCompanion] ==> typesedge.TraitWithCompanion
      }

      test("a type alias gives the companion of the aliased type") {
        testCompanionObject[aliases.CaseClassAlias] <==> Data("hearth.examples.typesedge.FinalCaseClass.type")
        testCompanionObjectValue[aliases.CaseClassAlias] ==> typesedge.FinalCaseClass
      }

      test("a class without a companion gives None") {
        testCompanionObject[typesedge.WithoutCompanion] <==> Data("<none>")
      }

      test("a case class declared in a trait, used through an object, gives the companion through the object") {
        import hearth.examples.classesedge.CaseClassesInTrait
        testCompanionObject[CaseClassesInTrait.UserInTrait] <==>
          Data("hearth.examples.classesedge.CaseClassesInTrait.UserInTrait.type")
        testCompanionObjectValue[CaseClassesInTrait.UserInTrait] ==> CaseClassesInTrait.UserInTrait
        TypesFixtures.testCompanionUnapplyCount[CaseClassesInTrait.UserInTrait] <==> Data(1)
      }

      test("a case class declared in an object local to a method gives its companion") {
        localObjectCompanion() ==> true
      }
    }

    group("methods: <:<, =:= for variance, bottom types and aliases") {
      import TypesFixtures.testComparisons

      val subtype = Data.map("<:<" -> Data(true), "=:=" -> Data(false))
      val same = Data.map("<:<" -> Data(true), "=:=" -> Data(true))
      val unrelated = Data.map("<:<" -> Data(false), "=:=" -> Data(false))

      test("Nothing and Null are subtypes of reference types, only Nothing of value types") {
        testComparisons[Nothing, String] <==> subtype
        testComparisons[Nothing, Int] <==> subtype
        testComparisons[Null, String] <==> subtype
        testComparisons[Null, Int] <==> unrelated
        testComparisons[Int, AnyVal] <==> subtype
        testComparisons[String, AnyRef] <==> subtype
        testComparisons[Int, Any] <==> subtype
      }

      test("declared variance of type parameters is respected") {
        testComparisons[List[Int], List[Any]] <==> subtype
        testComparisons[List[Any], List[Int]] <==> unrelated
        testComparisons[Set[Int], Set[Any]] <==> unrelated
        testComparisons[Any => Int, String => Any] <==> subtype
        testComparisons[String => Any, Any => Int] <==> unrelated
      }

      test("type aliases are the same as the aliased types, with their type parameters substituted") {
        testComparisons[aliases.IntAlias, Int] <==> same
        testComparisons[aliases.CaseClassAlias, typesedge.FinalCaseClass] <==> same
        testComparisons[aliases.ListAlias[Int], List[Int]] <==> same
        testComparisons[aliases.Flipped[Int, String], Either[String, Int]] <==> same
        testComparisons[aliases.Flipped[Int, String], Either[Int, String]] <==> unrelated
        testComparisons[aliases.Const[Int], String] <==> same
        testComparisons[aliases.Identity[Int], Int] <==> same
      }
    }

    group("methods: Type.{typeArguments, decompose1, decompose2, hasSameTypeConstructor} on type aliases") {
      import TypesFixtures.{testTypeArguments, testDecompose1, testDecompose2, testDecomposesTo}

      test("typeArguments of an alias reordering its type parameters are the aliased type's arguments") {
        testTypeArguments[aliases.Flipped[Int, String]] <==> Data.map(
          "Type.typeArguments" -> Data.list(Data("java.lang.String"), Data("scala.Int"))
        )
      }

      test("an alias reordering its type parameters is decomposed into the aliased type's arguments") {
        testDecompose2[aliases.Flipped[Int, String]] <==> Data.map(
          "decomposed" -> Data(true),
          "arg1" -> Data("java.lang.String"),
          "arg2" -> Data("scala.Int"),
          "reappliedToStringInt" -> Data("scala.util.Either[java.lang.String, scala.Int]"),
          "sameCtorAsMap" -> Data(false),
          "sameCtorAsEither" -> Data(true)
        )
        testDecomposesTo[aliases.Flipped[Int, String], Either[String, Int]] <==> Data.map(
          "decompose1RebuildsExpected" -> Data("<none>"),
          "decompose2RebuildsExpected" -> Data(true),
          "typeConstructorAndArgumentsRebuildExpected" -> Data(true),
          "hasSameTypeConstructor" -> Data(true)
        )
      }

      test("typeArguments of an alias ignoring its type parameter are the aliased type's (none)") {
        testTypeArguments[aliases.Const[Int]] <==> Data.map("Type.typeArguments" -> Data.list())
      }

      test("an alias ignoring its type parameter is decomposed as the aliased type") {
        testDecompose1[aliases.Const[Int]] <==> Data.map("decomposed" -> Data(false))
      }

      test("typeArguments of an alias to its type parameter are the type argument's arguments") {
        testTypeArguments[aliases.Identity[Option[Int]]] <==> Data.map(
          "Type.typeArguments" -> Data.list(Data("scala.Int"))
        )
      }

      test("an alias to its type parameter is decomposed as the type argument itself") {
        testDecompose1[aliases.Identity[Option[Int]]] <==> Data.map(
          "decomposed" -> Data(true),
          "arg" -> Data("scala.Int"),
          "reappliedToString" -> Data("scala.Option[java.lang.String]"),
          "sameCtorAsList" -> Data(false),
          "sameCtorAsOption" -> Data(true),
          "sameCtorAsSelf" -> Data(true)
        )
      }

      test("an alias with the same type parameters is decomposed as the aliased type") {
        testDecompose1[aliases.ListAlias[Int]] <==> Data.map(
          "decomposed" -> Data(true),
          "arg" -> Data("scala.Int"),
          "reappliedToString" -> Data("scala.collection.immutable.List[java.lang.String]"),
          "sameCtorAsList" -> Data(true),
          "sameCtorAsOption" -> Data(false),
          "sameCtorAsSelf" -> Data(true)
        )
      }
    }

    group("methods: Type.classOfType for abstract types") {
      import TypesFixtures.testClassOfType

      def classOfTypeParameter[T]: Data = testClassOfType[T]

      test("a type parameter has no runtime class") {
        classOfTypeParameter[Int] <==> Data.map("Type.classOfType" -> Data("not on classpath"))
      }
    }

    group("type Type.Cache and Type.Lazy") {
      import TypesFixtures.testTypeCacheAndLazy

      test("Type.Cache compares keys with =:=, computes getOrPut once, Type.Lazy computes once when first used") {
        testTypeCacheAndLazy <==> Data.map(
          "outside splice" -> Data.map(
            "miss on empty cache" -> Data(true),
            "get(Int)" -> Data("int"),
            "get(IntAlias)" -> Data("int"),
            "get(Long)" -> Data("<miss>"),
            "get(List[Int])" -> Data("list of int"),
            "get(ListAlias[Int])" -> Data("list of int"),
            "get(List[String])" -> Data("<miss>"),
            "getOrPut first" -> Data("string"),
            "getOrPut second" -> Data("string"),
            "getOrPut computations" -> Data(1),
            "Type.Lazy computations before use" -> Data(0),
            "Type.Lazy uses" -> Data.list(Data("scala.Long"), Data("scala.Long")),
            "Type.Lazy computations after 2 uses" -> Data(1)
          ),
          // Scala 3 runs each splice with its own Quotes, and the cache must not hand out values created outside it.
          "get(Int) inside a splice" -> Data(
            if (LanguageVersion.byHearth.isScala3) "found: <miss>" else "found: int"
          )
        )
      }
    }

    group("type TypeCodec: decoding") {
      import TypesFixtures.testTypeCodecDecoding

      test("non-literal types are not decoded, modules are, and Some/None/Left/Right codecs round-trip") {
        testTypeCodecDecoding <==> Data.map(
          "IntCodec on Int" -> Data("<not decoded>"),
          "IntCodec on String literal" -> Data("<not decoded>"),
          "StringCodec on String" -> Data("<not decoded>"),
          "BooleanCodec on Boolean" -> Data("<not decoded>"),
          "OptionCodec on Option[Int]" -> Data("<not decoded>"),
          "ModuleCodec on a case object" -> Data("TopLevelCaseObject"),
          "ModuleCodec on a nested case object" -> Data("Second"),
          "ModuleCodec on a class" -> Data("<not decoded>"),
          "None.type" -> Data.map("encoded" -> Data("scala.None.type"), "decoded" -> Data("None")),
          "Some[Int]" -> Data.map("encoded" -> Data("scala.Some[1]"), "decoded" -> Data("Some(1)")),
          "Left[Int, String]" -> Data.map(
            "encoded" -> Data("scala.util.Left[1, java.lang.String]"),
            "decoded" -> Data("Left(1)")
          ),
          "Right[Int, String]" -> Data.map(
            "encoded" -> Data("scala.util.Right[scala.Int, \"a\"]"),
            "decoded" -> Data("Right(a)")
          )
        )
      }
    }
  }
}
