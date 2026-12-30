package hearth
package cq

import hearth.data.Data

/** The rules are shared by the Scala 2 macro annotations and the Scala 3 plugin phase; they are tested here, where the
  * cross-quotes module is on the classpath.
  */
final class CrossMacroRulesSpec extends Suite {

  import CrossMacroRules.*

  private def options(steps: String*): Data = parseOptions(steps.toList) match {
    case Left(errors)  => Data.map("errors" -> Data.list(errors.map(Data(_))*))
    case Right(parsed) => Data.map("whitebox" -> Data(parsed.whitebox))
  }

  private def names(lists: List[String]*): List[List[Argument]] = lists.toList.map(_.map(Argument.Name(_)))

  private def matched(
      params: List[List[String]],
      receiver: Option[String],
      args: List[List[Argument]]
  ): Data = matchArguments("entry", "method", params, receiver, args) match {
    case Left(error)         => Data.map("error" -> Data(error))
    case Right(usesReceiver) => Data.map("usesReceiver" -> Data(usesReceiver))
  }

  group("CrossMacroRules.parseOptions") {

    test("reads no options as a blackbox entry point") {
      options() <==> Data.map("whitebox" -> Data(false))
    }

    test("reads whitebox") {
      options("whitebox") <==> Data.map("whitebox" -> Data(true))
    }

    test("reports unknown and repeated options") {
      options("blackbox", "whitebox", "whitebox") <==> Data.map(
        "errors" -> Data.list(
          Data("blackbox is not an option of CrossMacroBundle[Bundle] (options: whitebox)"),
          Data("option whitebox is given more than once")
        )
      )
    }
  }

  group("CrossMacroRules.matchArguments") {

    test("accepts all the parameters, in order, in the same lists") {
      matched(List(List("a", "b"), List("c")), None, names(List("a", "b"), List("c"))) <==>
        Data.map("usesReceiver" -> Data(false))
      matched(Nil, None, Nil) <==> Data.map("usesReceiver" -> Data(false))
    }

    test("accepts this of the holder before the parameters") {
      matched(List(List("a")), Some("this"), names(List("this", "a"))) <==> Data.map("usesReceiver" -> Data(true))
      matched(List(List("a")), Some("this"), names(List("b"))) <==> Data.map(
        "error" -> Data(
          "entry has to pass all of its parameters to method, in order and in the same parameter lists: expected (a), found (b) (the first argument may also be this)"
        )
      )
    }

    test("accepts the receiver of an implicit class before the parameters") {
      matched(List(List("a")), Some("self"), names(List("self", "a"))) <==> Data.map("usesReceiver" -> Data(true))
      matched(Nil, Some("self"), names(List("self"))) <==> Data.map("usesReceiver" -> Data(true))
      matched(List(List("a")), Some("self"), names(List("a"))) <==> Data.map("usesReceiver" -> Data(false))
    }

    test("reports reordered, merged, missing and computed arguments") {
      matched(List(List("a", "b")), None, names(List("b", "a"))) <==> Data.map(
        "error" -> Data(
          "entry has to pass all of its parameters to method, in order and in the same parameter lists: expected (a, b), found (b, a)"
        )
      )
      matched(List(List("a"), List("b")), None, names(List("a", "b"))) <==> Data.map(
        "error" -> Data(
          "entry has to pass all of its parameters to method, in order and in the same parameter lists: expected (a)(b), found (a, b)"
        )
      )
      matched(List(List("a")), None, Nil) <==> Data.map(
        "error" -> Data(
          "entry has to pass all of its parameters to method, in order and in the same parameter lists: expected (a), found no arguments"
        )
      )
      matched(List(List("a")), Some("self"), List(List(Argument.Other("a + 1")))) <==> Data.map(
        "error" -> Data(
          "entry has to pass all of its parameters to method, in order and in the same parameter lists: expected (a), found (a + 1) (the first argument may also be the receiver self)"
        )
      )
    }
  }
}
