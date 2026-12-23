package hearth
package fp

/** On Scala 3 `runSafe` outside of a matching `DirectStyle.scope` is a typer error. On Scala 2 it is reported by the
  * `@compileTimeOnly` fallback after typing, which `compileErrors` cannot observe.
  */
final class DirectStyleScopeScala3Spec extends MacroSuite {

  group("DirectStyle.runSafe outside of DirectStyle.scope (Scala 3)") {

    test("is reported when there is no scope at all") {
      compileErrors(
        """
        import hearth.fp.DirectStyle.runSafe
        runSafe(Option(1))
        """
      ).check(
        "runSafe(...), and any method taking an implicit DirectStyleScope[F], can only be used inside DirectStyle.scope[F] { ... }"
      )
    }

    test("is reported when the scope is of a different F") {
      compileErrors(
        """
        import hearth.fp.DirectStyle.{runSafe, scope}
        scope[Option](runSafe(List(1)))
        """
      ).check(
        "runSafe(...), and any method taking an implicit DirectStyleScope[F], can only be used inside DirectStyle.scope[F] { ... }"
      )
    }
  }
}
