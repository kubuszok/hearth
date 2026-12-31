package hearth

import hearth.data.Data

@CrossMacroBundle
private[hearth] trait EnvironmentFixturesBundle extends EnvironmentFixturesImpl { this: MacroCommonsScala2 =>

  override protected def platformCommonsExtractors: Data = {
    val commons: MacroCommons = this
    val notCommons: Any = "not a MacroCommons"
    def matches(result: Option[Any]): Data = Data(result.exists(_.asInstanceOf[AnyRef] eq commons))
    Data.map(
      "untyped" -> matches(MacroUntypedCommonsScala2.unapply(commons)),
      "typed" -> matches(MacroTypedCommonsScala2.unapply(commons)),
      "commons" -> (commons match {
        case MacroCommonsScala2(platformCommons) => Data(platformCommons.c.universe ne null)
        case _                                   => Data(false)
      }),
      "not commons" -> Data(MacroCommonsScala2.unapply(notCommons).isDefined),
      "std extensions" -> matches(std.StdExtensions.unapply(commons)),
      "nested in platform" -> (commons match {
        case MacroCommonsScala2(std.StdExtensions(withStd)) =>
          val typed: MacroCommons with MacroCommonsScala2 with std.StdExtensions = withStd
          Data(typed.IsCollection ne null)
        case _ => Data(false)
      }),
      "std extensions of not commons" -> Data(std.StdExtensions.unapply(notCommons).isDefined)
    )
  }
}
