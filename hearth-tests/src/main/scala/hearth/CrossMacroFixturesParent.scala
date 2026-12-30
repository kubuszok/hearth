package hearth

import hearth.data.Data

/** Methods that `CrossMacroInheritingBundle` inherits, in another file than the bundle trait. */
private[hearth] trait CrossMacroFixturesParent { this: MacroCommons =>

  def inheritedNoParameters: Expr[Data] = Expr(Data("inherited"))

  def inheritedTypeParameters[
      A1: Type,
      A2: Type,
      A3: Type,
      A4: Type,
      A5: Type,
      A6: Type,
      A7: Type,
      A8: Type,
      A9: Type,
      A10: Type,
      A11: Type,
      A12: Type,
      A13: Type,
      A14: Type,
      A15: Type,
      A16: Type,
      A17: Type,
      A18: Type,
      A19: Type,
      A20: Type,
      A21: Type,
      A22: Type
  ]: Expr[Data] = Expr(
    Data(
      Type[A1].plainPrint + ", " + Type[A2].plainPrint + ", " + Type[A3].plainPrint + ", " + Type[
        A4
      ].plainPrint + ", " + Type[A5].plainPrint + ", " + Type[A6].plainPrint + ", " + Type[A7].plainPrint + ", " + Type[
        A8
      ].plainPrint + ", " + Type[A9].plainPrint + ", " + Type[A10].plainPrint + ", " + Type[
        A11
      ].plainPrint + ", " + Type[A12].plainPrint + ", " + Type[A13].plainPrint + ", " + Type[
        A14
      ].plainPrint + ", " + Type[A15].plainPrint + ", " + Type[A16].plainPrint + ", " + Type[
        A17
      ].plainPrint + ", " + Type[A18].plainPrint + ", " + Type[A19].plainPrint + ", " + Type[
        A20
      ].plainPrint + ", " + Type[A21].plainPrint + ", " + Type[A22].plainPrint
    )
  )

  def inheritedManyParameters[
      A1: Type,
      A2: Type,
      A3: Type,
      A4: Type,
      A5: Type,
      A6: Type,
      A7: Type,
      A8: Type,
      A9: Type,
      A10: Type,
      A11: Type,
      A12: Type,
      A13: Type,
      A14: Type,
      A15: Type,
      A16: Type,
      A17: Type,
      A18: Type,
      A19: Type,
      A20: Type,
      A21: Type,
      A22: Type
  ](
      a1: Expr[A1],
      a2: Expr[A2],
      a3: Expr[A3],
      a4: Expr[A4],
      a5: Expr[A5],
      a6: Expr[A6],
      a7: Expr[A7],
      a8: Expr[A8],
      a9: Expr[A9],
      a10: Expr[A10],
      a11: Expr[A11],
      a12: Expr[A12],
      a13: Expr[A13],
      a14: Expr[A14],
      a15: Expr[A15],
      a16: Expr[A16],
      a17: Expr[A17],
      a18: Expr[A18],
      a19: Expr[A19],
      a20: Expr[A20],
      a21: Expr[A21],
      a22: Expr[A22]
  ): Expr[String] = {
    val typeNames = Expr(
      Type[A1].plainPrint + ", " + Type[A2].plainPrint + ", " + Type[A3].plainPrint + ", " + Type[
        A4
      ].plainPrint + ", " + Type[A5].plainPrint + ", " + Type[A6].plainPrint + ", " + Type[A7].plainPrint + ", " + Type[
        A8
      ].plainPrint + ", " + Type[A9].plainPrint + ", " + Type[A10].plainPrint + ", " + Type[
        A11
      ].plainPrint + ", " + Type[A12].plainPrint + ", " + Type[A13].plainPrint + ", " + Type[
        A14
      ].plainPrint + ", " + Type[A15].plainPrint + ", " + Type[A16].plainPrint + ", " + Type[
        A17
      ].plainPrint + ", " + Type[A18].plainPrint + ", " + Type[A19].plainPrint + ", " + Type[
        A20
      ].plainPrint + ", " + Type[A21].plainPrint + ", " + Type[A22].plainPrint
    )
    Expr.quote(
      List(
        Expr.splice(a1).toString,
        Expr.splice(a2).toString,
        Expr.splice(a3).toString,
        Expr.splice(a4).toString,
        Expr.splice(a5).toString,
        Expr.splice(a6).toString,
        Expr.splice(a7).toString,
        Expr.splice(a8).toString,
        Expr.splice(a9).toString,
        Expr.splice(a10).toString,
        Expr.splice(a11).toString,
        Expr.splice(a12).toString,
        Expr.splice(a13).toString,
        Expr.splice(a14).toString,
        Expr.splice(a15).toString,
        Expr.splice(a16).toString,
        Expr.splice(a17).toString,
        Expr.splice(a18).toString,
        Expr.splice(a19).toString,
        Expr.splice(a20).toString,
        Expr.splice(a21).toString,
        Expr.splice(a22).toString
      ).mkString(", ") + " (" + Expr.splice(typeNames) + ")"
    )
  }

  def inheritedCtor[F[_]](implicit F: Type.Ctor1[F]): Expr[Data] = {
    implicit val int: Type[Int] = Type.of[Int]
    Expr(Data(F[Int].plainPrint))
  }

  def inheritedSum(label: Expr[String], values: VarArgs[Int]): Expr[String] = {
    implicit val int: Type[Int] = Type.of[Int]
    val all = values.asSeqExpr
    Expr.quote(Expr.splice(label) + ": " + Expr.splice(all).sum.toString)
  }

  def inheritedReceiver[A: Type](receiver: Expr[A], label: Expr[String]): Expr[String] = {
    val typeName = Expr(Type[A].plainPrint)
    Expr.quote(Expr.splice(label) + ": " + Expr.splice(receiver).toString + " (" + Expr.splice(typeName) + ")")
  }

  // Not an entry point: it does not return an Expr.
  def inheritedHelper: Int = 1
}

// Declares nothing: every forwarder comes from the parent.
@CrossMacroBundle
private[hearth] trait CrossMacroInheritingBundle extends CrossMacroFixturesParent { this: MacroCommons => }

object CrossMacroInheritedFixtures {

  @CrossMacro
  def inheritedNoParameters: Data = CrossMacroBundle[CrossMacroInheritingBundle](_.inheritedNoParameters)

  @CrossMacro
  def inheritedTypeParameters[
      A1,
      A2,
      A3,
      A4,
      A5,
      A6,
      A7,
      A8,
      A9,
      A10,
      A11,
      A12,
      A13,
      A14,
      A15,
      A16,
      A17,
      A18,
      A19,
      A20,
      A21,
      A22
  ]: Data =
    CrossMacroBundle[CrossMacroInheritingBundle](
      _.inheritedTypeParameters[
        A1,
        A2,
        A3,
        A4,
        A5,
        A6,
        A7,
        A8,
        A9,
        A10,
        A11,
        A12,
        A13,
        A14,
        A15,
        A16,
        A17,
        A18,
        A19,
        A20,
        A21,
        A22
      ]
    )

  @CrossMacro
  def inheritedManyParameters[
      A1,
      A2,
      A3,
      A4,
      A5,
      A6,
      A7,
      A8,
      A9,
      A10,
      A11,
      A12,
      A13,
      A14,
      A15,
      A16,
      A17,
      A18,
      A19,
      A20,
      A21,
      A22
  ](
      a1: A1,
      a2: A2,
      a3: A3,
      a4: A4,
      a5: A5,
      a6: A6,
      a7: A7,
      a8: A8,
      a9: A9,
      a10: A10,
      a11: A11,
      a12: A12,
      a13: A13,
      a14: A14,
      a15: A15,
      a16: A16,
      a17: A17,
      a18: A18,
      a19: A19,
      a20: A20,
      a21: A21,
      a22: A22
  ): String =
    CrossMacroBundle[CrossMacroInheritingBundle](
      _.inheritedManyParameters[
        A1,
        A2,
        A3,
        A4,
        A5,
        A6,
        A7,
        A8,
        A9,
        A10,
        A11,
        A12,
        A13,
        A14,
        A15,
        A16,
        A17,
        A18,
        A19,
        A20,
        A21,
        A22
      ](a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22)
    )

  @CrossMacro
  def inheritedCtor[F[_]]: Data = CrossMacroBundle[CrossMacroInheritingBundle](_.inheritedCtor[F])

  @CrossMacro
  def inheritedSum(label: String, values: Int*): String =
    CrossMacroBundle[CrossMacroInheritingBundle](_.inheritedSum(label, values))

  implicit class InheritedReceiverOps[A](private val value: A) {

    @CrossMacro
    def inheritedReceiver(label: String): String =
      CrossMacroBundle[CrossMacroInheritingBundle](_.inheritedReceiver[A](value, label))
  }
}
