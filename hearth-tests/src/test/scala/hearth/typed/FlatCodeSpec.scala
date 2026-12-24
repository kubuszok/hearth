package hearth
package typed

import hearth.data.Data

/** Macro implementation is in [[FlatCodeFixturesImpl]] */
final class FlatCodeSpec extends MacroSuite {

  group("MatchCase.matchOnValues") {
    import FlatCodeFixtures.*

    test("dispatches on literal keys, the first case of a repeated key wins, other values fall to the default") {
      testMatchOnValues("a", "d") <==> Data(1)
      testMatchOnValues("b", "d") <==> Data(2)
      testMatchOnValues("c", "d") <==> Data(5)
      testMatchOnValues("x", "d") <==> Data("no match")
    }

    test("compares a key that is not a literal in a guard, in the order of the cases") {
      testMatchOnValues("d", "d") <==> Data(4)
      // a literal case before the computed key wins
      testMatchOnValues("b", "b") <==> Data(2)
    }

    test("gives the same results with the cases cut into chunks") {
      testMatchOnValuesInChunks("a", "d") <==> Data(1)
      testMatchOnValuesInChunks("b", "d") <==> Data(2)
      testMatchOnValuesInChunks("d", "d") <==> Data(4)
      testMatchOnValuesInChunks("c", "d") <==> Data(5)
      testMatchOnValuesInChunks("filler10", "d") <==> Data(110)
      testMatchOnValuesInChunks("x", "d") <==> Data("no match")
    }

    test("dispatches over hundreds of keys") {
      testMatchOnValuesOfMany("name0", 400) <==> Data(0)
      testMatchOnValuesOfMany("name250", 400) <==> Data(250)
      testMatchOnValuesOfMany("name399", 400) <==> Data(399)
      testMatchOnValuesOfMany("name400", 400) <==> Data("no match")
    }

    test("dispatches on Int and Char keys") {
      testMatchOnIntValues(0, 400) <==> Data(-1)
      testMatchOnIntValues(2500, 400) <==> Data(250)
      testMatchOnIntValues(2501, 400) <==> Data("no match")
      testMatchOnCharValues('b') <==> Data(2)
      testMatchOnCharValues('z') <==> Data("no match")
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
      run(5)(testFoldRightChunked(_, 10)) <==> Data.map(
        "result" -> Data(5),
        "tested" -> Data.list((0 to 5).map(Data(_))*)
      )
      run(37)(testFoldRightChunked(_, 40)) <==> Data.map(
        "result" -> Data(37),
        "tested" -> Data.list((0 to 37).map(Data(_))*)
      )
    }

    test("ends with the last expression when no item matches") {
      run(-1)(testFoldRightChunked(_, 40)) <==> Data.map(
        "result" -> Data("no match"),
        "tested" -> Data.list((0 until 40).map(Data(_))*)
      )
    }

    test("folds hundreds of items") {
      run(350)(testFoldRightChunked(_, 400)) <==> Data.map(
        "result" -> Data(350),
        "tested" -> Data.list((0 to 350).map(Data(_))*)
      )
    }
  }

  group("Expr.concatLists and List(VarArgs.from(items)*)") {
    import FlatCodeFixtures.{testConcatLists, testListOfVarArgs}

    def asData(list: List[Int]): Data = Data.list(list.map(Data(_))*)

    test("concatenate lists in order") {
      asData(testConcatLists(0)) <==> asData(Nil)
      asData(testConcatLists(1)) <==> asData(List(0))
      asData(testConcatLists(5)) <==> asData((0 until 5).toList)
      asData(testConcatLists(400)) <==> asData((0 until 400).toList)
    }

    test("build a list of the items in order") {
      asData(testListOfVarArgs(0)) <==> asData(Nil)
      asData(testListOfVarArgs(5)) <==> asData((0 until 5).toList)
      asData(testListOfVarArgs(400)) <==> asData((0 until 400).toList)
    }
  }
}
