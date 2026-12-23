/** Generates the CrossQuotesMacrosCtorMethods trait for Scala 2.
  *
  * Macro bundle validation in Scala 2 requires every macro implementation (`typeCtorNImpl`) to be a method of the bundle
  * class with the macro's exact type parameters, so one method per arity is needed - but all of them forward to the
  * hand-written `CrossQuotesMacros.typeCtorBody`, which builds `Type.CtorN.Bounded.Impl` for any arity.
  *
  * Uses [[ArityGen]] for shared naming helpers (paramName, lower, upper, etc.).
  */
object CrossQuotesMacrosGen {

  def generate(maxArity: Int = 22): String = {
    val sb = new StringBuilder
    sb ++= traitHeader
    sb ++= "\n"
    for (n <- 1 to maxArity) { sb ++= typeCtorNBody(n); sb ++= "\n" }
    for (n <- 1 to maxArity) { sb ++= typeCtorNFromUntypedBody(n); sb ++= "\n" }
    sb ++= traitFooter
    sb.toString
  }

  private val traitHeader: String =
    s"""package hearth
       |package cq
       |
       |// AUTO-GENERATED — DO NOT EDIT
       |// $$COVERAGE-OFF$$
       |// format: off
       |trait CrossQuotesMacrosCtorMethods { this: CrossQuotesMacros =>
       |""".stripMargin

  private val traitFooter: String = "}\n"

  private def tagParams(n: Int): String = {
    val bounds = (1 to n).flatMap { i =>
      Seq(s"${ArityGen.lower(i)}: c.WeakTypeTag[${ArityGen.lower(i)}]", s"${ArityGen.upper(i)}: c.WeakTypeTag[${ArityGen.upper(i)}]")
    }
    (bounds :+ s"HKTE: c.WeakTypeTag[HKT[${ArityGen.questionMarks(n)}]]").mkString(", ")
  }

  private def boundTypes(n: Int): String =
    (1 to n).flatMap(i => Seq(s"${ArityGen.lower(i)}.tpe", s"${ArityGen.upper(i)}.tpe")).mkString("List(", ", ", ")")

  /* Replaces `Type.CtorN.of[HKT]`, `Type.CtorN.UpperBounded.of[U1, ..., HKT]` and `Type.CtorN.Bounded.of[L1, U1, ..., HKT]`. */
  private def typeCtorNBody(n: Int): String =
    s"  protected def typeCtor${n}Body[${ArityGen.boundsPairs(n)}, HKT[${ArityGen.hktSlots(n)}]](implicit ${tagParams(n)}): c.Tree =\n" +
      s"    typeCtorBody($n, ${boundTypes(n)}, HKTE.tpe, None)\n"

  /* Replaces `Type.CtorN.fromUntyped[HKT](untyped)` (kept for the macros of the previous releases). */
  private def typeCtorNFromUntypedBody(n: Int): String =
    s"  protected def typeCtor${n}FromUntypedBody[${ArityGen.boundsPairs(n)}, HKT[${ArityGen.hktSlots(n)}]](untyped: c.Expr[Any])(implicit ${tagParams(n)}): c.Tree =\n" +
      s"    typeCtorBody($n, ${boundTypes(n)}, HKTE.tpe, Some(untyped.tree))\n"
}
