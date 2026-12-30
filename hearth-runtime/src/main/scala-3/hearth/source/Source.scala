package hearth
package source

import scala.language.implicitConversions

private[source] trait MethodNameCompanion {

  inline given derived: MethodName = ${ internal.runtime.SourceMacrosProxy.methodName }
}

private[source] trait LineCompanion {

  inline given derived: Line = ${ internal.runtime.SourceMacrosProxy.line }
}

private[source] trait FileCompanion {

  inline given derived: File = ${ internal.runtime.SourceMacrosProxy.file }
}

private[source] trait FileNameCompanion {

  inline given derived: FileName = ${ internal.runtime.SourceMacrosProxy.fileName }
}

private[source] trait TextCompanion {

  /** Materializes a [[Text]] by capturing the source text of `value` at the call site.
    *
    * @since 0.4.0
    */
  implicit inline def generate[T](inline value: T): Text[T] = ${ internal.runtime.SourceMacrosProxy.text[T]('value) }
}
