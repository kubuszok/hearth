package hearth
package typed

/** Macro implementation is in [[ClassesFixturesImpl]] */
final class CaseFieldOrderSpec extends MacroSuite {

  import CaseFieldOrderSpec.*

  group("typed.Classes") {

    group("method CaseClass.caseFieldValuesAt") {

      test("returns a class-private field in its declaration order") {
        ClassesFixtures.testCaseClassAllCaseFieldNamesInOrder(PrivateMiddleField(1, "two", 3)) <==> "(a, b, c)"
      }

      test("returns a class-private field available in the companion in its declaration order") {
        PrivateMiddleField.availableFieldsInOrder(PrivateMiddleField(1, "two", 3)) <==> "(a, b, c)"
      }

      test("skips a class-private field unavailable at the call site") {
        ClassesFixtures.testCaseClassCaseFieldNamesInOrder(PrivateMiddleField(1, "two", 3)) <==> "(a, c)"
      }
    }
  }
}
object CaseFieldOrderSpec {

  final case class PrivateMiddleField(a: Int, private val b: String, c: Int)
  object PrivateMiddleField {
    def availableFieldsInOrder(value: PrivateMiddleField): String =
      ClassesFixtures.testCaseClassCaseFieldNamesInOrder(value)
  }
}
