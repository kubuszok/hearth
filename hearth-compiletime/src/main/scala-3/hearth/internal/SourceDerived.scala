package hearth
package internal

import hearth.internal.runtime.{SourceMacros, SourceMacrosFactory}

import scala.quoted.*

final private[internal] class SourceDerived(q: Quotes)
    extends MacroCommonsScala3(using q),
      SourceMacrosImpl,
      SourceMacros

/** Registered as the implementation of the macros of `hearth.source` - not meant to be used directly. */
final class SourceMacrosFactoryImpl extends SourceMacrosFactory {

  def apply(q: Quotes): SourceMacros = new SourceDerived(q)
}
