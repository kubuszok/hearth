package hearth
package internal

import scala.reflect.macros.blackbox

final private[internal] class SourceDerived[C <: blackbox.Context](val c: C)
    extends MacroCommonsScala2
    with SourceMacrosImpl
    with runtime.SourceMacros

/** Registered as the implementation of the macros of `hearth.source` - not meant to be used directly. */
final class SourceMacrosFactoryImpl extends runtime.SourceMacrosFactory {

  def apply(c0: blackbox.Context): runtime.SourceMacros { val c: c0.type } = new SourceDerived[c0.type](c0)
}
