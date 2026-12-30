package hearth
package source

import scala.language.experimental.macros
import scala.language.implicitConversions

private[source] trait MethodNameCompanion {

  implicit def derived: MethodName = macro internal.runtime.SourceMacrosBundle.methodName
}

private[source] trait LineCompanion {

  implicit def derived: Line = macro internal.runtime.SourceMacrosBundle.line
}

private[source] trait FileCompanion {

  implicit def derived: File = macro internal.runtime.SourceMacrosBundle.file
}

private[source] trait FileNameCompanion {

  implicit def derived: FileName = macro internal.runtime.SourceMacrosBundle.fileName
}

private[source] trait TextCompanion {

  /** Materializes a [[Text]] by capturing the source text of `value` at the call site.
    *
    * @since 0.4.0
    */
  implicit def generate[T](value: T): Text[T] = macro internal.runtime.SourceMacrosBundle.text[T]
}
