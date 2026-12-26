package hearth
package typename

private[typename] trait TypeNameCompanion {

  inline given derived[A]: TypeName[A] = ${ internal.TypeNameDerived.derived[A] }
}
