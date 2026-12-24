package hearth
package typed

import hearth.data.Data

trait FlatCodeFixturesImpl { this: MacroCommons =>

  private def literal(expr: Expr[Int], what: String): Int = expr match {
    case Expr(value) => value
    case _           => Environment.reportErrorAndAbort(s"$what has to be a literal")
  }

  private def dataOf(i: Int): Expr[Data] = {
    val value = Expr(i)
    Expr.quote(hearth.data.Data(Expr.splice(value)))
  }

  private def noMatch: Expr[Data] = Expr.quote(hearth.data.Data("no match"))

  def testMatchOnString(name: Expr[String], dynamic: Expr[String], chunkSize: Expr[Int]): Expr[Data] = {
    implicit val DataType: Type[Data] = Type.of[Data]
    MatchCase.matchOnString[Data](
      name,
      List(
        Expr("a") -> dataOf(1),
        Expr("b") -> dataOf(2),
        Expr("a") -> dataOf(3),
        dynamic -> dataOf(4),
        Expr("c") -> dataOf(5)
      ),
      noMatch,
      literal(chunkSize, "chunkSize")
    )
  }

  def testMatchOnStringOfMany(name: Expr[String], count: Expr[Int]): Expr[Data] = {
    implicit val DataType: Type[Data] = Type.of[Data]
    val cases = (0 until literal(count, "count")).toList.map(i => Expr(s"name$i") -> dataOf(i))
    MatchCase.matchOnString[Data](name, cases, noMatch)
  }

  def testFoldRightChunked(isTarget: Expr[Int => Boolean], count: Expr[Int], chunkSize: Expr[Int]): Expr[Data] = {
    implicit val DataType: Type[Data] = Type.of[Data]
    val items = (0 until literal(count, "count")).toList
    Expr.foldRightChunked[Int, Data](items, noMatch, literal(chunkSize, "chunkSize")) { (i, rest) =>
      val index = Expr(i)
      val result = dataOf(i)
      Expr.quote(if (Expr.splice(isTarget)(Expr.splice(index))) Expr.splice(result) else Expr.splice(rest))
    }
  }

  def testConcatLists(count: Expr[Int]): Expr[List[Int]] = {
    implicit val IntType: Type[Int] = Type.of[Int]
    val parts = (0 until literal(count, "count")).toList.map { i =>
      val value = Expr(i)
      Expr.quote(List(Expr.splice(value)))
    }
    Expr.concatLists[Int](parts)
  }

  def testListOf(count: Expr[Int]): Expr[List[Int]] = {
    implicit val IntType: Type[Int] = Type.of[Int]
    Expr.listOf[Int]((0 until literal(count, "count")).toList.map(Expr(_)))
  }
}
