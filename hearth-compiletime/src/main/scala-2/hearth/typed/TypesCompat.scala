package hearth
package typed

private[typed] trait TypesCompat { this: MacroCommons =>

  trait TypeCompat { this: Type.type =>

    /** What `Type.Ctor1.of[G]` expands to when `G` is a type parameter of a method inside `Expr.quote`.
      *
      * @since 0.4.7
      */
    final def localCtor1[G[_]](name: String): Ctor1[G] =
      Ctor1.fromUntyped[G](CrossQuotes.localTypeParam(name, 1).asInstanceOf[UntypedType])

    /** What `Type.Ctor2.of[G]` expands to when `G` is a type parameter of a method inside `Expr.quote`.
      *
      * @since 0.4.7
      */
    final def localCtor2[G[_, _]](name: String): Ctor2[G] =
      Ctor2.fromUntyped[G](CrossQuotes.localTypeParam(name, 2).asInstanceOf[UntypedType])
  }
  trait TypeCodecCompat
}
