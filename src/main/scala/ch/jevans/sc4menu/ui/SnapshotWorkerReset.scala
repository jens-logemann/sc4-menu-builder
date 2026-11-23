package ch.jevans.sc4menu.ui

import javax.swing.SwingUtilities

enum SnapshotWorkerResetProfile:
  case FullReload, GeneratedOutputDelta, LocaleResources

enum SnapshotForegroundResetScope:
  case All, EntryAnalysisAndRows

trait SnapshotWorkerResetHost:
  def cancelForeground(scope: SnapshotForegroundResetScope): Unit
  def cancelRowSnapshotPrewarm(): Unit
  def finishBusy(): Unit
  def cancelPluginPrewarm(): Unit
  def cancelManifestValidation(): Unit
  def forgetForeground(scope: SnapshotForegroundResetScope): Unit
  def resetManifestValidation(): Unit

/** Worker sequencing only; snapshot/cache/store/UI reset policies remain at the caller. */
final class SnapshotWorkerReset(host: SnapshotWorkerResetHost):
  def reset(profile: SnapshotWorkerResetProfile): Unit =
    require(SwingUtilities.isEventDispatchThread, "Snapshot worker reset must run on the EDT")
    val scope = profile match
      case SnapshotWorkerResetProfile.LocaleResources => SnapshotForegroundResetScope.EntryAnalysisAndRows
      case _                                         => SnapshotForegroundResetScope.All
    val resetsManifest = profile match
      case SnapshotWorkerResetProfile.FullReload => true
      case _ => false
    host.cancelForeground(scope)
    profile match
      case SnapshotWorkerResetProfile.GeneratedOutputDelta | SnapshotWorkerResetProfile.LocaleResources =>
        host.cancelRowSnapshotPrewarm()
      case _ => ()
    host.finishBusy()
    host.cancelPluginPrewarm()
    if resetsManifest then host.cancelManifestValidation()
    host.forgetForeground(scope)
    if resetsManifest then host.resetManifestValidation()
