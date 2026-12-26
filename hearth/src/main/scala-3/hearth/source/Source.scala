package hearth
package source

import scala.language.implicitConversions

private[source] trait MethodNameCompanion {

  inline given derived: MethodName = ${ internal.SourceDerived.methodNameImpl }
}

private[source] trait LineCompanion {

  inline given derived: Line = ${ internal.SourceDerived.lineImpl }
}

private[source] trait FileCompanion {

  inline given derived: File = ${ internal.SourceDerived.fileImpl }
}

private[source] trait FileNameCompanion {

  inline given derived: FileName = ${ internal.SourceDerived.fileNameImpl }
}

private[source] trait TextCompanion {

  /** Materializes a [[Text]] by capturing the source text of `value` at the call site.
    *
    * @since 0.4.0
    */
  implicit inline def generate[T](inline value: T): Text[T] = ${ internal.SourceDerived.textImpl[T]('value) }
}
