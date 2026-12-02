package hearth
package examples
package exprsedge

object EnclosingInheriting extends InheritedMembers {
  def offset: Int = 3

  /** Inlined, the call keeps referring to the member through `this` of the enclosing object. */
  inline def callInherited(x: Int): Int = inheritedDef(x)
}
