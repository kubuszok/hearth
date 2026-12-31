package hearth

import hearth.examples.adapters.{AdapterConfig, AdapterShow, AdapterSubject}

// Entry points that only Scala 3 sources can write: in `extension` blocks (top-level and in an object) and givens.

extension [A](value: A) {

  @CrossMacro
  def describeTopLevel(label: String): String =
    CrossMacroBundle[CrossMacroFixturesBundle](_.describeReceiver[A](value, label))
}

@CrossMacroBundle
private[hearth] trait CrossMacroScala3FixturesBundle { this: MacroCommons =>

  def withSeparator(f: Expr[AdapterConfig ?=> String]): Expr[String] =
    Expr.quote(Expr.splice(f)(using AdapterConfig("|")))
}

object CrossMacroScala3Fixtures {

  @CrossMacro
  def withSeparator(f: AdapterConfig ?=> String): String =
    CrossMacroBundle[CrossMacroScala3FixturesBundle](_.withSeparator(f))

  extension [A](list: List[A]) {

    def notAnEntryPoint: Int = list.size

    @CrossMacro
    def describeInExtension: String = CrossMacroBundle[CrossMacroFixturesBundle](_.describeList[A](list))
  }

  @CrossMacro
  given derivedGiven[A]: AdapterShow[A] = CrossMacroBundle[CrossMacroFixturesBundle](_.derivedShow[A])

  def subject: AdapterSubject = AdapterSubject("given")
}
