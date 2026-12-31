package hearth
package typed

@CrossMacroBundle
private[typed] trait TypesFixturesBundle extends TypesFixturesImpl { this: MacroCommonsScala2 =>

  override def wildcardUpperBoundedBy[A: Type]: ?? =
    UntypedType.as_??(c.universe.internal.typeBounds(c.universe.definitions.NothingTpe, UntypedType.fromTyped[A]))
}
