package hearth
package typed

import hearth.data.Data

/** Macro implementation is in [[FlatCodeFixturesImpl]] */
final class FlatCodeSpec extends MacroSuite {

  group("MatchCase.matchOnString") {
    import FlatCodeFixtures.{testMatchOnString, testMatchOnStringOfMany}

    test("dispatches on literal names, the first case of a repeated name wins, other names fall to the default") {
      testMatchOnString("a", "d", 32) <==> Data(1)
      testMatchOnString("b", "d", 32) <==> Data(2)
      testMatchOnString("c", "d", 32) <==> Data(5)
      testMatchOnString("x", "d", 32) <==> Data("no match")
    }

    test("compares a name that is not a literal in a guard, in the order of the cases") {
      testMatchOnString("d", "d", 32) <==> Data(4)
      // a literal case before the computed name wins
      testMatchOnString("b", "b", 32) <==> Data(2)
    }

    test("gives the same results with the cases cut into chunks") {
      testMatchOnString("a", "d", 2) <==> Data(1)
      testMatchOnString("b", "d", 2) <==> Data(2)
      testMatchOnString("d", "d", 2) <==> Data(4)
      testMatchOnString("c", "d", 2) <==> Data(5)
      testMatchOnString("x", "d", 2) <==> Data("no match")
      testMatchOnString("d", "d", 1) <==> Data(4)
    }

    test("dispatches over hundreds of names") {
      testMatchOnStringOfMany("name0", 400) <==> Data(0)
      testMatchOnStringOfMany("name250", 400) <==> Data(250)
      testMatchOnStringOfMany("name399", 400) <==> Data(399)
      testMatchOnStringOfMany("name400", 400) <==> Data("no match")
    }
  }

  group("Expr.foldRightChunked") {
    import FlatCodeFixtures.testFoldRightChunked

    def run(target: Int)(build: (Int => Boolean) => Data): Data = {
      val tested = List.newBuilder[Int]
      val result = build { i =>
        tested += i
        i == target
      }
      Data.map("result" -> result, "tested" -> Data.list(tested.result().map(Data(_))*))
    }

    test("tests the items in order and only as far as needed, with or without chunks") {
      val expected = Data.map("result" -> Data(5), "tested" -> Data.list((0 to 5).map(Data(_))*))
      run(5)(testFoldRightChunked(_, 10, 16)) <==> expected
      run(5)(testFoldRightChunked(_, 10, 2)) <==> expected
      run(5)(testFoldRightChunked(_, 10, 3)) <==> expected
    }

    test("ends with the last expression when no item matches") {
      run(-1)(testFoldRightChunked(_, 7, 3)) <==> Data.map(
        "result" -> Data("no match"),
        "tested" -> Data.list((0 until 7).map(Data(_))*)
      )
    }

    test("folds hundreds of items") {
      run(350)(testFoldRightChunked(_, 400, 16)) <==> Data.map(
        "result" -> Data(350),
        "tested" -> Data.list((0 to 350).map(Data(_))*)
      )
    }
  }

  group("Expr.concatLists and Expr.listOf") {
    import FlatCodeFixtures.{testConcatLists, testListOf}

    def asData(list: List[Int]): Data = Data.list(list.map(Data(_))*)

    test("concatenate lists in order") {
      asData(testConcatLists(0)) <==> asData(Nil)
      asData(testConcatLists(1)) <==> asData(List(0))
      asData(testConcatLists(5)) <==> asData((0 until 5).toList)
      asData(testConcatLists(400)) <==> asData((0 until 400).toList)
    }

    test("build a list of the items in order") {
      asData(testListOf(0)) <==> asData(Nil)
      asData(testListOf(5)) <==> asData((0 until 5).toList)
      asData(testListOf(400)) <==> asData((0 until 400).toList)
    }
  }
}
