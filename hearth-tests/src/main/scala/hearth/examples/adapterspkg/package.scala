package hearth.examples

// Kept next to AdaptersPackageCompat.scala, which the compiler has to type first for the cyclic reference to show up.
package object adapterspkg extends AdaptersPackageCompat {

  def packageObjectMember: String = "package object member"
}
