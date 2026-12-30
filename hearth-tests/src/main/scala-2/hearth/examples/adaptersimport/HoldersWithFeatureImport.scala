package hearth.examples.adaptersimport

import hearth.{CrossMacro, CrossMacroBundle, CrossMacroFixturesBundle}
import hearth.data.Data

import scala.language.experimental.macros

// The user's import of the feature, which the generated `macro` defs use (instead of a generated member).
object ImportingHolder {

  @CrossMacro
  def noParameters: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.noParameters)

  @CrossMacro
  def phantom[A]: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.phantomTypeParameter[A])
}
