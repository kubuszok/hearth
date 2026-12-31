package hearth
package crossquotes

import hearth.data.Data
import hearth.examples.kinds.*

/** Cross-Quotes recognise type constructor evidences by their type (they extend `Type.Ctor`), not by their names. */
@CrossMacroBundle
trait CtorMarkerFixturesImpl { this: MacroCommons =>

  /** An evidence of a kind that Hearth does not ship: only `asUntyped` matters to Cross-Quotes. */
  trait EvidenceK2[HKT[_[_], _]] extends Type.Ctor
  object EvidenceK2 {
    def fromUntyped[HKT[_[_], _]](untyped: UntypedType): EvidenceK2[HKT] = new EvidenceK2[HKT] {
      val asUntyped: UntypedType = untyped
    }
  }

  /** An evidence of a kind that Hearth ships (`F[_, _]`) but of another type than `Type.Ctor2`. */
  trait OtherEvidence2[HKT[_, _]] extends Type.Ctor
  object OtherEvidence2 {
    def fromUntyped[HKT[_, _]](untyped: UntypedType): OtherEvidence2[HKT] = new OtherEvidence2[HKT] {
      val asUntyped: UntypedType = untyped
    }
  }

  private def constructorOf[A](tpe: Type[A]): UntypedType = {
    implicit val A: Type[A] = tpe
    UntypedType.typeConstructor(UntypedType.fromTyped[A])
  }

  def testEvidenceOfUnsupportedKind: Expr[Data] =
    usingEvidenceK2[HigherKindedWithExtra](
      EvidenceK2.fromUntyped[HigherKindedWithExtra](constructorOf(Type.of[HigherKindedWithExtra[Option, Int]]))
    )

  private def usingEvidenceK2[G[_[_], _]](implicit G: EvidenceK2[G]): Expr[Data] = {
    val typeOf = Expr(Type.of[Option[G[Option, String]]].plainPrint)
    val nested = Expr.quote {
      val inner: Option[G[Some, Long]] = None
      Expr.splice {
        val innerTypeOf = Expr(Type.of[G[Some, Long]].plainPrint)
        Expr.quote(Expr.splice(innerTypeOf) + " " + inner.isEmpty.toString)
      }
    }
    Expr.quote {
      val value: Option[G[Option, String]] = None
      val lambda: G[Option, Boolean] => String = (_: G[Option, Boolean]) => "lambda"
      val anonymous = new ContainerK2[G] {
        def value: String = "anonymous class"
      }
      Data.map(
        "Type.of" -> Data(Expr.splice(typeOf)),
        "Expr.quote" -> Data(value.isEmpty),
        "lambda" -> Data(lambda.toString.nonEmpty),
        "anonymous class" -> Data(anonymous.value),
        "nested" -> Data(Expr.splice(nested))
      )
    }
  }

  def testEvidenceOfOtherTypeForSupportedKind: Expr[Data] =
    usingOtherEvidence2[Arity2](OtherEvidence2.fromUntyped[Arity2](constructorOf(Type.of[Arity2[Int, String]])))

  private def usingOtherEvidence2[G[_, _]](implicit G: OtherEvidence2[G]): Expr[Data] = {
    val typeOf = Expr(Type.of[G[Boolean, Char]].plainPrint)
    Expr.quote {
      val value: Option[G[Boolean, Char]] = None
      Data.map("Type.of" -> Data(Expr.splice(typeOf)), "Expr.quote" -> Data(value.isEmpty))
    }
  }
}
