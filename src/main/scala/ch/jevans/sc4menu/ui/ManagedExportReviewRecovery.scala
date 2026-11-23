package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{MenuEditDraft, MenuEntryRef}
import java.util.concurrent.atomic.AtomicBoolean

/** Single-use pending draft/review ownership shared by recovery and physical-save acknowledgement. */
private[ui] final class ManagedExportReviewRecovery(
    val owner: ManagedProjectAutosaveController,
    val generation: Long,
    pending: Vector[(String, MenuEntryRef)],
    active: Vector[(String, MenuEntryRef)],
    activeIsDurable: () => Boolean,
    val currentDraft: () => Option[MenuEditDraft],
    val restoreDraft: Boolean = false
):
  private val consumed = AtomicBoolean()
  def acknowledge(): Unit = consumed.set(true)
  def claim(): Option[Vector[(String, MenuEntryRef)]] =
    if consumed.compareAndSet(false, true) then Some((pending ++ (if activeIsDurable() then Vector.empty else active)).distinct)
    else None
