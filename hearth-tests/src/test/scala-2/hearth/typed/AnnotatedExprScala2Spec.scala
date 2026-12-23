package hearth
package typed

/** Macro implementation is in [[AnnotatedExprFixtures]] */
final class AnnotatedExprScala2Spec extends MacroSuite {

  group("Expr.annotated (Scala 2)") {

    // scalac compares each registered @nowarn with the ones registered before by their positions, so it takes at
    // least two of them, typed before the expansion is positioned, to see whether they have positions of their own.
    test("@nowarn typed inside the macro, more than once in a file, compiles") {
      AnnotatedExprFixtures.testNowarnTypecheckedInMacro(1) ==> 1
      AnnotatedExprFixtures.testNowarnTypecheckedInMacro("two") ==> "two"
      AnnotatedExprFixtures.testNowarnTypecheckedInMacro(3.0) ==> 3.0
    }
  }
}
