package hearth
package typed
package annotationorder

import hearth.examples.methods.{ExampleAnnotation, ExampleAnnotation2}

@ExampleAnnotation2(3)
final case class AnnotatedLater(@ExampleAnnotation a: Int) {
  @ExampleAnnotation def total(@ExampleAnnotation arg: Int): Int = a + arg
}
