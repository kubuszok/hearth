package hearth
package examples
package owners

/** Where an expansion keeps its owner for the expansions it causes, as a library's macros would. */
object OwnerRecord {
  @volatile var current: Option[ExpansionOwner] = None
}
