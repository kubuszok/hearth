package hearth

import hearth.data.Data
import hearth.examples.adapters.AdapterConfig

// Entry points in another compilation than the bundle trait (which `hearth-tests`' main sources define): like a module
// depending on the macro library, they use the bundle class compiled there.
object CrossMacroOtherModule {

  @CrossMacro
  def typeParameters[A, B, C]: Data = CrossMacroBundle[CrossMacroFixturesBundle](_.typeParameters[A, B, C])

  @CrossMacro
  def implicitConfig[A](value: A)(implicit config: AdapterConfig): String =
    CrossMacroBundle[CrossMacroFixturesBundle](_.implicitConfig[A](value)(config))

  @CrossMacro
  def whiteboxResult[A, B, C]: Any = CrossMacroBundle[CrossMacroFixturesBundle].whitebox(_.typeParameters[A, B, C])
}
