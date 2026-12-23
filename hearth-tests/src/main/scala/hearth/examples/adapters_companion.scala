package hearth
package examples
package adapters

final case class AdapterDerived(value: Int)
object AdapterDerived extends hearth.MacroAdaptersCompanionCompat
