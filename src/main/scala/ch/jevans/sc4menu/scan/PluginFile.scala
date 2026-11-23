package ch.jevans.sc4menu.scan

import java.nio.file.Path

enum PluginFileState:
  case Enabled
  case Disabled

enum PluginFileKind:
  case Dat
  case Sc4Lot
  case Sc4Desc
  case Sc4Model

final case class PluginFile(
    path: Path,
    relativePath: Path,
    kind: PluginFileKind,
    state: PluginFileState,
    sizeBytes: Long,
    modifiedMillis: Long
):
  def isEnabled: Boolean = state == PluginFileState.Enabled

final case class PluginDirectoryMetadata(
    path: Path,
    relativePath: Path,
    modifiedMillis: Long
)

object PluginFile:
  def isAppleDoubleSidecar(path: Path): Boolean =
    path.getFileName != null && path.getFileName.toString.startsWith("._")

  def classify(path: Path): Option[(PluginFileKind, PluginFileState)] =
    if isAppleDoubleSidecar(path) then None
    else
      val name = path.getFileName.toString.toLowerCase(java.util.Locale.ROOT)
      name match
        case n if n.endsWith(".dat") =>
          Some(PluginFileKind.Dat -> PluginFileState.Enabled)
        case n if n.endsWith(".dat.disabled") =>
          Some(PluginFileKind.Dat -> PluginFileState.Disabled)
        case n if n.endsWith(".sc4lot") =>
          Some(PluginFileKind.Sc4Lot -> PluginFileState.Enabled)
        case n if n.endsWith(".sc4lot.disabled") =>
          Some(PluginFileKind.Sc4Lot -> PluginFileState.Disabled)
        case n if n.endsWith(".sc4desc") =>
          Some(PluginFileKind.Sc4Desc -> PluginFileState.Enabled)
        case n if n.endsWith(".sc4desc.disabled") =>
          Some(PluginFileKind.Sc4Desc -> PluginFileState.Disabled)
        case n if n.endsWith(".sc4model") =>
          Some(PluginFileKind.Sc4Model -> PluginFileState.Enabled)
        case n if n.endsWith(".sc4model.disabled") =>
          Some(PluginFileKind.Sc4Model -> PluginFileState.Disabled)
        case _ =>
          None
