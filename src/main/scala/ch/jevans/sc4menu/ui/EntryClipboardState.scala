package ch.jevans.sc4menu.ui

/** A pending cut reserves its payload identity; settlement cannot clear a newer clipboard. */
final class EntryClipboardState:
  private var contents: Option[EntryTransferPayload] = None
  private var reserved = Vector.empty[EntryTransferPayload]
  def current: Option[EntryTransferPayload] = contents
  def current_=(value: Option[EntryTransferPayload]): Unit = contents = value

  def paste(payload: EntryTransferPayload)(submit: (Boolean => Unit) => Boolean): Boolean =
    val token = contents.filter(value => payload.mode.isMove && (value eq payload))
    if token.exists(value => reserved.exists(_ eq value)) then return false
    token.foreach(value => reserved :+= value)
    var settled = false
    def complete(changed: Boolean): Unit =
      if !settled then
        settled = true
        token.foreach { value =>
          reserved = reserved.filterNot(_ eq value)
          if changed && contents.exists(_ eq value) then contents = None
        }
    try
      val admitted = submit(complete)
      if !admitted then complete(false)
      admitted
    catch
      case error: Throwable =>
        complete(false)
        throw error
