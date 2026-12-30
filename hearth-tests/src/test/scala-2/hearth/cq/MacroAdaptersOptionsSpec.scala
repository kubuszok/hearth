package hearth
package cq

import hearth.data.Data

/** The options reader is shared by the Scala 2 macro annotation and the Scala 3 plugin phase; it is tested here, where
  * the cross-quotes module is on the classpath.
  */
final class MacroAdaptersOptionsSpec extends Suite {

  import MacroAdaptersOptions.Argument.{Reference, Unreadable}

  private def reference(source: String): MacroAdaptersOptions.Argument = Reference(source.split('.').toList, source)

  private def parsed(arguments: MacroAdaptersOptions.Argument*): Data =
    MacroAdaptersOptions.parse(arguments.toList) match {
      case Left(errors)  => Data.map("errors" -> Data.list(errors.map(Data(_))*))
      case Right(result) => Data.map("whitebox" -> Data(result.whitebox))
    }

  private val unreadable =
    "options have to be written out in the annotation as references to them (MacroAdapters.Whitebox), not computed, stored in vals or passed as named arguments or varargs"

  group("MacroAdaptersOptions.parse") {

    test("reads no options as blackbox") {
      parsed() <==> Data.map("whitebox" -> Data(false))
    }

    test("reads MacroAdapters.Whitebox, also qualified with its package") {
      parsed(reference("MacroAdapters.Whitebox")) <==> Data.map("whitebox" -> Data(true))
      parsed(reference("hearth.MacroAdapters.Whitebox")) <==> Data.map("whitebox" -> Data(true))
      parsed(reference("_root_.hearth.MacroAdapters.Whitebox")) <==> Data.map("whitebox" -> Data(true))
    }

    test("rejects a bare option name, which only an import could resolve") {
      parsed(reference("Whitebox")) <==> Data.map(
        "errors" -> Data.list(
          Data("write the option Whitebox as MacroAdapters.Whitebox, the annotation cannot rely on imports")
        )
      )
    }

    test("rejects a name that is not an option") {
      parsed(reference("MacroAdapters.Blackbox")) <==> Data.map(
        "errors" -> Data.list(
          Data("MacroAdapters.Blackbox is not an option of @MacroAdapters (options: MacroAdapters.Whitebox)")
        )
      )
    }

    test("rejects options it cannot read: vals, named arguments, varargs, computed values") {
      List(
        reference("Options.whitebox"),
        reference("whiteboxOption"),
        Unreadable("whitebox = true"),
        Unreadable("options: _*"),
        Unreadable("true")
      ).foreach { argument =>
        val source = argument match {
          case Reference(_, source) => source
          case Unreadable(source)   => source
        }
        parsed(argument) <==> Data.map(
          "errors" -> Data.list(Data(s"cannot read the option $source passed to @MacroAdapters: $unreadable"))
        )
      }
    }

    test("rejects an option passed more than once") {
      parsed(reference("MacroAdapters.Whitebox"), reference("hearth.MacroAdapters.Whitebox")) <==> Data.map(
        "errors" -> Data.list(Data("MacroAdapters.Whitebox is passed more than once"))
      )
    }

    test("reports every problem at once") {
      parsed(Unreadable("true"), reference("MacroAdapters.Blackbox")) <==> Data.map(
        "errors" -> Data.list(
          Data(s"cannot read the option true passed to @MacroAdapters: $unreadable"),
          Data("MacroAdapters.Blackbox is not an option of @MacroAdapters (options: MacroAdapters.Whitebox)")
        )
      )
    }
  }
}
