package hearth
package typed

import hearth.data.Data

@CrossMacroBundle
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

  def testMatchOnValues(name: Expr[String], dynamic: Expr[String]): Expr[Data] = {
    implicit val DataType: Type[Data] = Type.of[Data]
    implicit val StringType: Type[String] = Type.of[String]
    MatchCase.matchOnValues[String, Data](
      name,
      List(
        Expr("a") -> dataOf(1),
        Expr("b") -> dataOf(2),
        Expr("a") -> dataOf(3),
        dynamic -> dataOf(4),
        Expr("c") -> dataOf(5)
      ),
      noMatch
    )
  }

  /** Like [[testMatchOnValues]], but with fillers between the cases, so that they end up in different chunks. */
  def testMatchOnValuesInChunks(name: Expr[String], dynamic: Expr[String]): Expr[Data] = {
    implicit val DataType: Type[Data] = Type.of[Data]
    implicit val StringType: Type[String] = Type.of[String]
    val fillers = (0 until 40).toList.map(i => Expr(s"filler$i") -> dataOf(100 + i))
    MatchCase.matchOnValues[String, Data](
      name,
      (Expr("a") -> dataOf(1)) :: fillers ++ List(
        Expr("b") -> dataOf(2),
        Expr("a") -> dataOf(3),
        dynamic -> dataOf(4),
        Expr("c") -> dataOf(5)
      ),
      noMatch
    )
  }

  def testMatchOnValuesOfMany(name: Expr[String], count: Expr[Int]): Expr[Data] = {
    implicit val DataType: Type[Data] = Type.of[Data]
    implicit val StringType: Type[String] = Type.of[String]
    val cases = (0 until literal(count, "count")).toList.map(i => Expr(s"name$i") -> dataOf(i))
    MatchCase.matchOnValues[String, Data](name, cases, noMatch)
  }

  def testMatchOnIntValues(key: Expr[Int], count: Expr[Int]): Expr[Data] = {
    implicit val DataType: Type[Data] = Type.of[Data]
    implicit val IntType: Type[Int] = Type.of[Int]
    val cases = (0 until literal(count, "count")).toList.map(i => Expr(i * 10) -> dataOf(i))
    MatchCase.matchOnValues[Int, Data](key, (Expr(0) -> dataOf(-1)) :: cases, noMatch)
  }

  def testMatchOnCharValues(key: Expr[Char]): Expr[Data] = {
    implicit val DataType: Type[Data] = Type.of[Data]
    implicit val CharType: Type[Char] = Type.of[Char]
    MatchCase.matchOnValues[Char, Data](key, List(Expr('a') -> dataOf(1), Expr('b') -> dataOf(2)), noMatch)
  }

  def testFoldRightChunked(isTarget: Expr[Int => Boolean], count: Expr[Int]): Expr[Data] = {
    implicit val DataType: Type[Data] = Type.of[Data]
    val items = (0 until literal(count, "count")).toList
    Expr.foldRightChunked[Int, Data](items, noMatch) { (i, rest) =>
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

  /** `List(xs*)` with `VarArgs.from`: one call, flat for any number of items. */
  def testListOfVarArgs(count: Expr[Int]): Expr[List[Int]] = {
    implicit val IntType: Type[Int] = Type.of[Int]
    val items = (0 until literal(count, "count")).toList.map(Expr(_))
    Expr.quote(List[Int](Expr.splice(VarArgs.from[Int](items))*))
  }
}
