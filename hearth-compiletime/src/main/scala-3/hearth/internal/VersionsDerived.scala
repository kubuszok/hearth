package hearth
package internal

import hearth.internal.runtime.{VersionsMacros, VersionsMacrosFactory}

import scala.quoted.*

final private[internal] class VersionsDerived(q: Quotes)
    extends MacroCommonsScala3(using q),
      VersionsMacrosImpl,
      VersionsMacros

/** Registered as the implementation of the macros of `JDKVersion` and `ScalaVersion` - not meant to be used directly.
  */
final class VersionsMacrosFactoryImpl extends VersionsMacrosFactory {

  def apply(q: Quotes): VersionsMacros = new VersionsDerived(q)
}
