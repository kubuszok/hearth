package hearth
package typed

@CrossMacroBundle
trait KebsPortingFixturesImpl { this: MacroCommons =>

  /** Issue: children of a sealed type declared in a trait come back prefixed with the trait's `this` instead of the
    * prefix of the type asked about, so they are not subtypes of it and `Expr.singletonOf(...).upcast` fails.
    */
  def testChildTypesOf[A: Type]: Expr[String] =
    Expr(
      Type
        .directChildren[A]
        .toList
        .flatMap(_.toList)
        .map { case (_, child) =>
          import child.Underlying as C
          Type.plainPrint[C]
        }
        .mkString(", ")
    )

  /** Same as [[testChildTypesOf]], but materializes a singleton of every child and upcasts it to `A` - which fails with
    * an assertion if the children are not seen from the prefix of `A`.
    */
  def testCasesOf[A: Type]: Expr[List[A]] = {
    val cases = Type.directChildren[A].toList.flatMap(_.toList).map { case (_, child) =>
      import child.Underlying as C
      Expr.singletonOf[C].get.upcast[A]
    }
    cases.foldRight(Expr.quote(List.empty[A]))((head, tail) => Expr.quote(Expr.splice(head) +: Expr.splice(tail)))
  }

  /** Issue: `directChildren` of an alias of an alias of an `Enumeration` value type returns `None`. */
  def testChildrenNamesOf[A: Type]: Expr[String] =
    Expr(Type.directChildren[A] match {
      case None           => "None"
      case Some(children) => children.toList.map(_._1).mkString("List(", ", ", ")")
    })
}
