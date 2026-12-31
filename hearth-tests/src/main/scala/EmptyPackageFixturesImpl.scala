import hearth.CrossMacroBundle

trait InEmptyPackage[A]
object InEmptyPackage { trait Nested[A] }

/** Defined in the empty package on purpose, its types can be referred to only from there. */
@CrossMacroBundle
trait EmptyPackageFixturesImpl { this: hearth.MacroCommons =>

  def testTypeOfInEmptyPackage[A: Type]: Expr[String] = Expr(
    List(
      Type.of[InEmptyPackage[A]].plainPrint,
      Type.of[InEmptyPackage[Option[A]]].plainPrint,
      Type.of[InEmptyPackage.Nested[A]].plainPrint
    ).mkString(", ")
  )

  def testExprQuoteInEmptyPackage[A: Type]: Expr[String] = Expr.quote {
    val instance = new InEmptyPackage[A] { override def toString: String = "instance" }
    val instances: List[InEmptyPackage[A]] = Nil
    val nested: Option[InEmptyPackage.Nested[A]] = None
    s"$instance, $instances, $nested"
  }
}
