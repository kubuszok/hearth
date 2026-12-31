package hearth
package typed

@CrossMacroBundle
private[typed] trait TypesFixturesBundle extends TypesFixturesImpl { this: MacroCommonsScala3 =>

  override def wildcardUpperBoundedBy[A: Type]: ?? =
    UntypedType.as_??(
      quotes.reflect.TypeBounds(quotes.reflect.TypeRepr.of[Nothing], UntypedType.fromTyped[A])
    )
}
