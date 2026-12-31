package hearth
package crossquotes

import hearth.data.Data
import hearth.examples.kinds.Arity2
import hearth.examples.userctors.{Alg, OtherAlg, ValBox}

/** Which type constructor evidence Cross-Quotes use when there are several in scope, and where they look for them. */
@CrossMacroBundle
trait CtorEvidenceRulesFixturesImpl { this: MacroCommons =>

  trait EvidenceK2[HKT[_[_], _]] extends Type.Ctor
  object EvidenceK2 {
    def fromUntyped[HKT[_[_], _]](untyped: UntypedType): EvidenceK2[HKT] = new EvidenceK2[HKT] {
      val asUntyped: UntypedType = untyped
    }
  }

  trait OtherEvidence2[HKT[_, _]] extends Type.Ctor
  object OtherEvidence2 {
    def fromUntyped[HKT[_, _]](untyped: UntypedType): OtherEvidence2[HKT] = new OtherEvidence2[HKT] {
      val asUntyped: UntypedType = untyped
    }
  }

  trait EvidenceValK[HKT[_ <: AnyVal, _[_]]] extends Type.Ctor
  object EvidenceValK {
    def fromUntyped[HKT[_ <: AnyVal, _[_]]](untyped: UntypedType): EvidenceValK[HKT] = new EvidenceValK[HKT] {
      val asUntyped: UntypedType = untyped
    }
  }

  private def constructorOf[A](tpe: Type[A]): UntypedType = {
    implicit val A: Type[A] = tpe
    UntypedType.typeConstructor(UntypedType.fromTyped[A])
  }
  private def algEvidence[G[_[_], _]]: EvidenceK2[G] =
    EvidenceK2.fromUntyped[G](constructorOf(Type.of[Alg[Option, Int]]))
  private def otherAlgEvidence[G[_[_], _]]: EvidenceK2[G] =
    EvidenceK2.fromUntyped[G](constructorOf(Type.of[OtherAlg[Option, Int]]))

  final class ClassMember[G[_[_], _]](implicit G: EvidenceK2[G]) {
    def describe: Expr[Data] = describeK2[G]
  }

  trait TraitMember {
    type G[F[_], A]
    implicit def G: EvidenceK2[G]
    def describe: Expr[Data] = {
      val typeOf = Expr(Type.of[G[Option, Int]].plainPrint)
      Expr.quote {
        val value: Option[G[Option, Int]] = None
        Data.map("Type.of" -> Data(Expr.splice(typeOf)), "Expr.quote" -> Data(value.isEmpty))
      }
    }
  }

  final class EvidenceHolder[G[_[_], _]](implicit val evidence: EvidenceK2[G])

  // `describeK2` is not given the evidence explicitly: it has to find it in the enclosing class.
  private def describeK2[G[_[_], _]](implicit G: EvidenceK2[G]): Expr[Data] = {
    val typeOf = Expr(Type.of[G[Option, Int]].plainPrint)
    Expr.quote {
      val value: Option[G[Option, Int]] = None
      Data.map("Type.of" -> Data(Expr.splice(typeOf)), "Expr.quote" -> Data(value.isEmpty))
    }
  }

  private def importedNamed[G[_[_], _]](holder: EvidenceHolder[G]): Expr[Data] = {
    import holder.evidence
    val typeOf = Expr(Type.of[G[Option, Int]].plainPrint)
    Expr.quote {
      val value: Option[G[Option, Int]] = None
      Data.map("Type.of" -> Data(Expr.splice(typeOf)), "Expr.quote" -> Data(value.isEmpty))
    }
  }

  private def importedWildcard[G[_[_], _]](holder: EvidenceHolder[G]): Expr[Data] = {
    import holder.*
    val typeOf = Expr(Type.of[G[Option, Int]].plainPrint)
    Expr.quote {
      val value: Option[G[Option, Int]] = None
      Data.map("Type.of" -> Data(Expr.splice(typeOf)), "Expr.quote" -> Data(value.isEmpty))
    }
  }

  def testEvidencesOutsideOfTheMethod: Expr[Data] = {
    val classMember = new ClassMember[Alg]()(algEvidence[Alg]).describe
    val traitMember = new TraitMember {
      type G[F[_], A] = Alg[F, A]
      def G: EvidenceK2[G] = algEvidence[G]
    }.describe
    val named = importedNamed[Alg](new EvidenceHolder[Alg]()(algEvidence[Alg]))
    val wildcard = importedWildcard[Alg](new EvidenceHolder[Alg]()(algEvidence[Alg]))
    Expr.quote {
      Data.map(
        "class member" -> Expr.splice(classMember),
        "trait member" -> Expr.splice(traitMember),
        "named import" -> Expr.splice(named),
        "wildcard import" -> Expr.splice(wildcard)
      )
    }
  }

  // The evidences stand for different constructors, so the result tells which one was used.
  def testBuiltInEvidenceWins: Expr[Data] =
    builtInAndUser[Arity2](
      Type.Ctor2.fromUntyped[Arity2](constructorOf(Type.of[Either[Int, String]])),
      OtherEvidence2.fromUntyped[Arity2](constructorOf(Type.of[Arity2[Int, String]]))
    )

  private def builtInAndUser[G[_, _]](implicit builtIn: Type.Ctor2[G], user: OtherEvidence2[G]): Expr[Data] = {
    hearth.fp.ignore(builtIn, user)
    val typeOf = Expr(Type.of[G[Boolean, Char]].plainPrint)
    Expr.quote(Data(Expr.splice(typeOf)))
  }

  def testInnerEvidenceShadowsOuter: Expr[Data] = shadowing[Alg](algEvidence[Alg])

  private def shadowing[G[_[_], _]](implicit evidence: EvidenceK2[G]): Expr[Data] = {
    hearth.fp.ignore(evidence)
    locally {
      implicit val evidence: EvidenceK2[G] = otherAlgEvidence[G]
      val typeOf = Expr(Type.of[G[Option, Int]].plainPrint)
      Expr.quote(Data(Expr.splice(typeOf)))
    }
  }

  def testBoundedEvidences: Expr[Data] = {
    val upperBounded = upperBoundedBuiltIn[BoundedCtors.F1](
      Type.Ctor1.UpperBounded.of[BoundedCtors.Marker, BoundedCtors.F1]
    )
    val bounded = boundedBuiltIn[BoundedCtors.G1](
      Type.Ctor1.Bounded.of[BoundedCtors.SubMarker, BoundedCtors.Marker, BoundedCtors.G1]
    )
    val user = boundedUser[ValBox](EvidenceValK.fromUntyped[ValBox](constructorOf(Type.of[ValBox[Int, Option]])))
    Expr.quote {
      Data.map(
        "upper-bounded built-in" -> Expr.splice(upperBounded),
        "bounded built-in" -> Expr.splice(bounded),
        "bounded user-defined" -> Expr.splice(user)
      )
    }
  }

  private def upperBoundedBuiltIn[G[_ <: BoundedCtors.Marker]](implicit
      G: Type.Ctor1.UpperBounded[BoundedCtors.Marker, G]
  ): Expr[Data] = {
    val typeOf = Expr(Type.of[G[BoundedCtors.SubMarker]].plainPrint)
    Expr.quote {
      val value: Option[G[BoundedCtors.SubMarker]] = None
      Data.map("Type.of" -> Data(Expr.splice(typeOf)), "Expr.quote" -> Data(value.isEmpty))
    }
  }

  private def boundedBuiltIn[G[_ >: BoundedCtors.SubMarker <: BoundedCtors.Marker]](implicit
      G: Type.Ctor1.Bounded[BoundedCtors.SubMarker, BoundedCtors.Marker, G]
  ): Expr[Data] = {
    val typeOf = Expr(Type.of[G[BoundedCtors.Marker]].plainPrint)
    Expr.quote {
      val value: Option[G[BoundedCtors.Marker]] = None
      Data.map("Type.of" -> Data(Expr.splice(typeOf)), "Expr.quote" -> Data(value.isEmpty))
    }
  }

  private def boundedUser[G[_ <: AnyVal, _[_]]](implicit G: EvidenceValK[G]): Expr[Data] = {
    val typeOf = Expr(Type.of[G[Long, Option]].plainPrint)
    Expr.quote {
      val value: Option[G[Long, Option]] = None
      Data.map("Type.of" -> Data(Expr.splice(typeOf)), "Expr.quote" -> Data(value.isEmpty))
    }
  }
}
