package hearth

import hearth.data.Data

// `with` in a self-type, as sources shared with Scala 2 without -Xsource:3 write it (Scala 3.10 does not parse it).
@CrossMacroBundle
private[hearth] trait CrossMacroWithSelfTypeBundle { this: MacroCommons with CrossMacroHelpers =>

  def answerThroughWith: Expr[Data] = answer
}

object CrossMacroWithSelfTypeApi {

  @CrossMacro
  def answer: Data = CrossMacroBundle[CrossMacroWithSelfTypeBundle](_.answerThroughWith)
}
