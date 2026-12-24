package hearth
package crossquotes

import hearth.NegCompiler.{
  compile,
  compileWithoutCrossQuotesPlugin,
  inMacroCommons,
  isScala3,
  isUntypedCrossQuotes,
  macroAnnotations
}

/** Mistakes in user-defined type constructors, reported with the same messages on Scala 2 and Scala 3 (the compiler is
  * run in a separate JVM, because `compileErrors` does not run macro annotations nor the phases after the typer).
  */
final class UserCtorCompileErrorsSpec extends MacroSuite {

  // The compilers may report errors of different definitions in a different order.
  implicit private class CheckEach(private val output: String) {
    def checkEach(messages: String*): Unit = messages.foreach(message => output.check(message))
  }

  group("@GenerateCtor: misuse is reported while the macro library compiles") {

    test("on something that is not a trait, or a trait not following the convention") {
      compile(
        "Mistakes.scala" -> inMacroCommons(
          """
          @GenerateCtor class OnAClass[HKT[_]] extends Type.Ctor { val asUntyped: UntypedType = ??? }
          @GenerateCtor object OnAnObject
          @GenerateCtor trait NoTypeParameters extends Type.Ctor
          @GenerateCtor trait NotAConstructor[A] extends Type.Ctor
          @GenerateCtor trait NoMarker[HKT[_]]
          @GenerateCtor trait ExtraAbstract[HKT[_]] extends Type.Ctor { def extra: Int }
          @GenerateCtor trait Conflict[HKT[_]] extends Type.Ctor
          object Conflict { def of: Int = 1 }
          """
        )
      )(macroAnnotations*).checkEach(
        "@GenerateCtor: can only annotate a trait, and OnAClass is a class",
        "@GenerateCtor: can only annotate a trait, and OnAnObject is an object",
        "@GenerateCtor: NoTypeParameters has to take the type constructor as its last type parameter",
        "@GenerateCtor: the last type parameter of NotAConstructor (A) has to be a type constructor",
        "@GenerateCtor: NoMarker has to extend Type.Ctor",
        "@GenerateCtor: ExtraAbstract has abstract members that cannot be generated: extra",
        "@GenerateCtor: the companion of Conflict already defines of, which @GenerateCtor generates"
      )
    }

    test("on apply and unapply whose signatures do not follow the convention") {
      compile(
        "Mistakes.scala" -> inMacroCommons(
          """
          @GenerateCtor trait WrongCount[HKT[_, _]] extends Type.Ctor {
            def apply[A](implicit A: Type[A]): Type[HKT[A, A]]
          }
          @GenerateCtor trait WrongKind[HKT[_[_]]] extends Type.Ctor {
            def apply[F](implicit F: Type[F]): Type[HKT[Option]]
          }
          @GenerateCtor trait NoEvidences[HKT[_]] extends Type.Ctor {
            def apply[A]: Type[HKT[A]]
          }
          @GenerateCtor trait OtherEvidence[HKT[_]] extends Type.Ctor {
            def apply[A](implicit A: Type[Int]): Type[HKT[A]]
          }
          @GenerateCtor trait TypeForConstructor[HKT[_[_]]] extends Type.Ctor {
            def apply[F[_]](implicit F: Type[F]): Type[HKT[F]]
          }
          @GenerateCtor trait CtorForProperType[HKT[_]] extends Type.Ctor {
            def apply[A](implicit A: Type.Ctor1[A]): Type[HKT[A]]
          }
          @GenerateCtor trait WrongResult[HKT[_]] extends Type.Ctor {
            def apply[A](implicit A: Type[A]): HKT[A]
          }
          @GenerateCtor trait WrongUnapply[HKT[_]] extends Type.Ctor {
            def unapply(x: Int): Option[??]
          }
          @GenerateCtor trait WrongArity[HKT[_, _]] extends Type.Ctor {
            def unapply[X](X: Type[X]): Option[??]
          }
          @GenerateCtor trait WrongElement[HKT[_]] extends Type.Ctor {
            def unapply[X](X: Type[X]): Option[Int]
          }
          """
        )
      )(macroAnnotations*).checkEach(
        "@GenerateCtor: apply of WrongCount has to take one type parameter per parameter of HKT (2), but takes 1",
        "@GenerateCtor: type parameter F of apply of WrongKind does not have the kind of the parameter 1 of HKT",
        "@GenerateCtor: apply of NoEvidences has to take exactly one implicit evidence per type parameter, in one parameter list",
        "@GenerateCtor: the evidence A of apply of OtherEvidence has to be the evidence of its type parameter A (its last type argument)",
        "@GenerateCtor: the evidence F of apply of TypeForConstructor has to be a type constructor evidence (e.g. Type.Ctor1[F])",
        "@GenerateCtor: the evidence A of apply of CtorForProperType has to be a Type[A]",
        "@GenerateCtor: apply of WrongResult has to return Type[HKT[...]]",
        "@GenerateCtor: unapply of WrongUnapply has to have the signature unapply[X](X: Type[X]): Option[...]",
        "@GenerateCtor: unapply of WrongArity has to return one value per parameter of HKT (2), but returns 1",
        "@GenerateCtor: unapply of WrongElement cannot return Int: each value has to be ??, UntypedType or an evidence of a type constructor"
      )
    }

    test("without -Ymacro-annotations on Scala 2, or without the Cross-Quotes plugin on Scala 3") {
      val source = "Annotated.scala" -> inMacroCommons("@GenerateCtor trait Annotated[HKT[_]] extends Type.Ctor")
      if (isScala3)
        compileWithoutCrossQuotesPlugin(source)().check(
          "@GenerateCtor needs the hearth-cross-quotes compiler plugin on Scala 3"
        )
      else
        compile(source)().check("@GenerateCtor needs the -Ymacro-annotations compiler option on Scala 2")
    }
  }

  group("Hand-written type constructors need no annotation, flag or plugin feature") {

    test("compile without -Ymacro-annotations on Scala 2") {
      compile(
        "HandWritten.scala" -> inMacroCommons(
          """
          trait CtorK2[HKT[_[_], _]] extends Type.Ctor {
            final def apply[F[_], A](implicit F: Type.Ctor1[F], A: Type[A]): Type[HKT[F, A]] =
              Type.Ctor.applyArguments[HKT[F, A]](this)(F.asUntyped, UntypedType.fromTyped[A])
          }
          object CtorK2 {
            def of[HKT[_[_], _]](implicit HKT: Type.Ctor.Of[CtorK2[HKT]]): CtorK2[HKT] = new CtorK2[HKT] {
              val asUntyped: UntypedType = HKT.asUntyped
            }
          }
          def algCtor = CtorK2.of[hearth.examples.userctors.Alg]
          """
        )
      )().checkNot("error")
    }
  }

  group("Type.Ctor.Of: mistakes in the evidence type are reported while the macro library compiles") {

    test(
      "a type that is not an evidence, a constructor that is not the last type argument, a type parameter without an evidence"
    ) {
      // Scala 3 stops at the first phase that reports errors, so each mistake is compiled on its own.
      compile(
        "NotAnEvidence.scala" -> inMacroCommons(
          """
          trait NotAnEvidence[HKT[_[_]]]
          def of = implicitly[Type.Ctor.Of[NotAnEvidence[hearth.examples.kinds.HigherKinded1]]]
          """
        )
      )().check("does not extend Type.Ctor, so it is not a type constructor evidence")
      compile(
        "Misordered.scala" -> inMacroCommons(
          """
          trait Misordered[HKT[_[_]], A] extends Type.Ctor
          def of = implicitly[Type.Ctor.Of[Misordered[hearth.examples.kinds.HigherKinded1, Int]]]
          """
        )
      )().check(
        "(Int) is not a type constructor, while by convention the constructor is the last type argument of a Type.Ctor"
      )
      compile(
        "NoEvidence.scala" -> inMacroCommons(
          """
          trait EvidenceK2[HKT[_[_], _]] extends Type.Ctor
          def of[G[_[_], _]] = implicitly[Type.Ctor.Of[EvidenceK2[G]]]
          """
        )
      )().check("`G` is a type parameter of `of`, so the type constructor it stands for is unknown here")
    }
  }

  group("Cross-Quotes: several evidences of one constructor in scope are reported as ambiguous") {

    def ambiguous(names: String): String =
      s"Cross-Quotes: several type constructor evidences of G are in implicit scope ($names), so it is ambiguous which constructor G stands for - keep only one of them"

    // The untyped rewriting does not use evidences of its own types, and turns each Type.CtorN into a given.
    def untyped(builtIn: Boolean): String =
      if (builtIn) "Ambiguous given instances: both given instance"
      else "Reference to G within quotes requires a given scala.quoted.Type[G]"
    def expected(names: String, builtIn: Boolean): String =
      if (isScala3 && isUntypedCrossQuotes) untyped(builtIn) else ambiguous(names)

    test("in one method") {
      compile(
        "Ambiguous.scala" -> inMacroCommons(
          """
          trait EvidenceA[HKT[_[_], _]] extends Type.Ctor
          trait EvidenceB[HKT[_[_], _]] extends Type.Ctor
          def quoted[G[_[_], _]](implicit second: EvidenceB[G], first: EvidenceA[G]): Expr[Option[G[Option, Int]]] =
            Expr.quote(Option.empty[G[Option, Int]])
          """
        )
      )().check(expected("first, second", builtIn = false))
    }

    test("in a method and in its class") {
      compile(
        "Ambiguous.scala" -> inMacroCommons(
          """
          trait EvidenceA[HKT[_[_], _]] extends Type.Ctor
          trait EvidenceB[HKT[_[_], _]] extends Type.Ctor
          final class Holder[G[_[_], _]](implicit first: EvidenceA[G]) {
            def quoted(implicit second: EvidenceB[G]): Expr[Option[G[Option, Int]]] =
              Expr.quote(Option.empty[G[Option, Int]])
          }
          """
        )
      )().check(expected("first, second", builtIn = false))
    }

    test("two built-in evidences") {
      compile(
        "Ambiguous.scala" -> inMacroCommons(
          """
          def quoted[G[_]](implicit first: Type.Ctor1[G], second: Type.Ctor1[G]): Expr[Option[G[Int]]] =
            Expr.quote(Option.empty[G[Int]])
          """
        )
      )().check(expected("first, second", builtIn = true))
    }
  }

  group("With the untyped Cross-Quotes (typed=false) on Scala 3") {

    test("user-defined evidences work outside of quotes but are not used by them") {
      val output = compile(
        "Untyped.scala" -> inMacroCommons(
          """
          @GenerateCtor trait CtorK2[HKT[_[_], _]] extends Type.Ctor {
            def apply[F[_], A](implicit F: Type.Ctor1[F], A: Type[A]): Type[HKT[F, A]]
          }
          def ofAlg: CtorK2[hearth.examples.userctors.Alg] = CtorK2.of[hearth.examples.userctors.Alg]
          def quoted[G[_[_], _]](implicit G: CtorK2[G]): Expr[Option[G[Option, Int]]] =
            Expr.quote(Option.empty[G[Option, Int]])
          """
        )
      )(macroAnnotations*)
      // That rewriting runs before the typer, so it cannot tell an evidence by its type: only Type.CtorN/CtorK1 are used.
      if (isScala3 && isUntypedCrossQuotes) {
        output.check("Reference to G within quotes requires a given scala.quoted.Type[G]")
        output.checkNot("Type.Ctor.Of", "@GenerateCtor")
      } else output.checkNot("error")
    }
  }
}
