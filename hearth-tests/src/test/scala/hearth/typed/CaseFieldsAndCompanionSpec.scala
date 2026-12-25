package hearth
package typed

import hearth.data.Data

/** Macro implementation is in [[ClassesFixturesImpl]] */
final class CaseFieldsAndCompanionSpec extends MacroSuite {

  import CaseFieldsAndCompanionSpec.*

  group("typed.Classes") {

    group("method CaseClass.caseFields") {

      test("does not list a companion member named like a case field") {
        ClassesFixtures.testCaseClassCaseFieldNames[CompanionValNamedLikeField] <==> "(a, b)"
      }

      test("is read in an inferred-type val of the case class's own companion") {
        CompanionValNamedLikeField.a <==> "(a, b)"
        CompanionValNamedLikeField.ab <==> "(a, b)"
      }
    }

    group("methods of a case class") {

      test("a companion member named like a case field is neither a case field nor a constructor argument") {
        ClassesFixtures.testCaseFieldAndConstructorArgumentFlags[CompanionValNamedLikeField] <==> Data(
          List(
            Data.map(
              "name" -> Data("a"),
              "isCaseField" -> Data(true),
              "isConstructorArgument" -> Data(true),
              "constructorArgumentIndex" -> Data("0")
            ),
            Data.map(
              "name" -> Data("b"),
              "isCaseField" -> Data(true),
              "isConstructorArgument" -> Data(true),
              "constructorArgumentIndex" -> Data("1")
            )
          )
        )
      }
    }
  }
}
object CaseFieldsAndCompanionSpec {

  final case class CompanionValNamedLikeField(a: Int, b: String)
  object CompanionValNamedLikeField {
    // Inferred types: on Scala 3 they are typed by expanding the transparent macro, while the class is being listed.
    val a = ClassesFixtures.testCaseClassCaseFieldNames[CompanionValNamedLikeField]
    val ab = ClassesFixtures.testCaseClassCaseFieldNames[CompanionValNamedLikeField]
  }
}
