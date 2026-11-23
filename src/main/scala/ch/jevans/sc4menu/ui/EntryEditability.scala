package ch.jevans.sc4menu.ui

final case class EntryEditability(editable: Boolean, reason: Option[String])

object EntryEditability:
  val Editable: EntryEditability = EntryEditability(editable = true, reason = None)

  def forDisplayedEntry(
      overwritten: Boolean,
      blocked: Boolean,
      expandedRelatedFloraMember: Boolean
  ): EntryEditability =
    if overwritten then readOnly("overridden entries are read-only")
    else if blocked then readOnly("blocked entries are read-only")
    else if expandedRelatedFloraMember then readOnly("related flora cycle members are edited through the representative entry")
    else Editable

  def draftSourcePlaceholder: EntryEditability =
    readOnly("draft source placeholders are read-only")

  private def readOnly(reason: String): EntryEditability =
    EntryEditability(editable = false, reason = Some(reason))
