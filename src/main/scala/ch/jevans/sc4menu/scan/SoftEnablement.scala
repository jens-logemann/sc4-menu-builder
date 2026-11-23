package ch.jevans.sc4menu.scan

import java.nio.file.Path

final case class SoftEnablement(overrides: Map[Path, PluginFileState] = Map.empty):
  def effectiveState(file: PluginFile): PluginFileState =
    overrides.getOrElse(file.path, file.state)

  def isEffectivelyEnabled(file: PluginFile): Boolean =
    effectiveState(file) == PluginFileState.Enabled

  def withState(file: PluginFile, state: PluginFileState): SoftEnablement =
    if state == file.state then copy(overrides = overrides - file.path)
    else copy(overrides = overrides.updated(file.path, state))

  def toggle(file: PluginFile): SoftEnablement =
    val next =
      if isEffectivelyEnabled(file) then PluginFileState.Disabled
      else PluginFileState.Enabled
    withState(file, next)

  def pendingHardChanges(files: Iterable[PluginFile]): Vector[PendingHardStateChange] =
    files.iterator
      .flatMap { file =>
        val effective = effectiveState(file)
        Option.when(effective != file.state)(PendingHardStateChange(file.path, file.state, effective))
      }
      .toVector
      .sortBy(_.path.toString.toLowerCase(java.util.Locale.ROOT))

final case class PendingHardStateChange(path: Path, from: PluginFileState, to: PluginFileState):
  def description: String = s"$path: $from -> $to"
