package hearth
package examples
package parsed_annotations

// Scala 2 does not allow passing a sequence to an annotation's vararg parameter.
final case class AnnotatedWithSpreadVararg(
    @withVarargs("p", Seq("s1", "s2")*) a: Int
)
