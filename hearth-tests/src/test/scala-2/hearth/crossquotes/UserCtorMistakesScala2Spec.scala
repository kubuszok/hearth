package hearth
package crossquotes

/** Scala 2 only: mistakes in user-defined type constructors that `Type.Ctor.Of` reports while the macro library
  * compiles (on Scala 3 the Cross-Quotes plugin reports the same ones, after the typer, which `compileErrors` does not
  * run).
  */
final class UserCtorMistakesScala2Spec extends MacroSuite {

  group("User-defined type constructors (Scala 2): mistakes reported by Type.Ctor.Of") {

    test("an evidence type that does not extend Type.Ctor") {
      compileErrors(
        """
        trait Logic { this: hearth.MacroCommons =>
          trait NotAnEvidence[HKT[_[_]]]
          def of = implicitly[Type.Ctor.Of[NotAnEvidence[hearth.examples.kinds.HigherKinded1]]]
        }
        """
      ).check("does not extend Type.Ctor, so it is not a type constructor evidence")
    }

    test("an evidence type whose last type argument is not the constructor") {
      compileErrors(
        """
        trait Logic { this: hearth.MacroCommons =>
          trait Misordered[HKT[_[_]], A] extends Type.Ctor
          def of = implicitly[Type.Ctor.Of[Misordered[hearth.examples.kinds.HigherKinded1, Int]]]
        }
        """
      ).check(
        "(Int) is not a type constructor, while by convention the constructor is the last type argument of a Type.Ctor"
      )
    }

    test("a type parameter of an enclosing method without an evidence of it") {
      compileErrors(
        """
        trait Logic { this: hearth.MacroCommons =>
          trait EvidenceK2[HKT[_[_], _]] extends Type.Ctor
          def of[G[_[_], _]] = implicitly[Type.Ctor.Of[EvidenceK2[G]]]
        }
        """
      ).check("`G` is a type parameter of `of`, so the type constructor it stands for is unknown here")
    }
  }
}
