package hearth
package internal

import scala.reflect.macros.blackbox

final private[internal] class VersionsDerived[C <: blackbox.Context](val c: C)
    extends MacroCommonsScala2
    with VersionsMacrosImpl
    with runtime.VersionsMacros

/** Registered as the implementation of the macros of `JDKVersion` and `ScalaVersion` - not meant to be used directly.
  */
final class VersionsMacrosFactoryImpl extends runtime.VersionsMacrosFactory {

  def apply(c0: blackbox.Context): runtime.VersionsMacros { val c: c0.type } = new VersionsDerived[c0.type](c0)
}
