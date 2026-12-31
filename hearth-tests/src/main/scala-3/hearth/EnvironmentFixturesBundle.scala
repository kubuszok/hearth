package hearth

import hearth.data.Data

@CrossMacroBundle
private[hearth] trait EnvironmentFixturesBundle extends EnvironmentFixturesImpl { this: MacroCommonsScala3 =>

  override protected def platformCommonsExtractors: Data = {
    val commons: MacroCommons = this
    val notCommons: Any = "not a MacroCommons"
    def matches(result: Option[Any]): Data = Data(result.exists(_.asInstanceOf[AnyRef] eq commons))
    Data.map(
      "untyped" -> matches(MacroUntypedCommonsScala3.unapply(commons)),
      "typed" -> matches(MacroTypedCommonsScala3.unapply(commons)),
      "commons" -> (commons match {
        case MacroCommonsScala3(platformCommons) => Data(platformCommons.quotes.reflect ne null)
        case _                                   => Data(false)
      }),
      "not commons" -> Data(MacroCommonsScala3.unapply(notCommons).isDefined),
      "std extensions" -> matches(std.StdExtensions.unapply(commons)),
      "nested in platform" -> (commons match {
        case MacroCommonsScala3(std.StdExtensions(withStd)) =>
          val typed: MacroCommons & MacroCommonsScala3 & std.StdExtensions = withStd
          Data(typed.IsCollection ne null)
        case _ => Data(false)
      }),
      "std extensions of not commons" -> Data(std.StdExtensions.unapply(notCommons).isDefined)
    )
  }
}
