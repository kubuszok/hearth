package hearth
package typename

private[typename] trait TypeNameCompanion {

  inline given derived[A]: TypeName[A] = ${ internal.runtime.TypeNameMacrosProxy.derived[A] }
}
