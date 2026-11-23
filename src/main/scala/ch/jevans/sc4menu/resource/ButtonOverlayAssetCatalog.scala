package ch.jevans.sc4menu.resource

import java.nio.file.{Files, Path}
import java.util.Locale
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

enum ButtonOverlayAssetKind:
  case FullIcon
  case Mask

final case class ButtonOverlayAsset(
    label: String,
    path: Path,
    kind: ButtonOverlayAssetKind,
    pngBytes: Vector[Byte]
):
  override def toString: String = label

final case class ButtonOverlayAssetCatalog(
    assets: Vector[ButtonOverlayAsset],
    diagnostics: Vector[String]
):
  def masks: Vector[ButtonOverlayAsset] =
    assets.filter(_.kind == ButtonOverlayAssetKind.Mask)

  def fullIcons: Vector[ButtonOverlayAsset] =
    assets.filter(_.kind == ButtonOverlayAssetKind.FullIcon)

object ButtonOverlayAssetCatalog:
  val Empty: ButtonOverlayAssetCatalog =
    ButtonOverlayAssetCatalog(Vector.empty, Vector.empty)

  def scan(canonicalTreeSourceFolder: Option[Path]): ButtonOverlayAssetCatalog =
    canonicalTreeSourceFolder.flatMap(collectionRoot).map(scanRoot).getOrElse(Empty)

  def scanRoot(root: Path): ButtonOverlayAssetCatalog =
    val maskDirectory = root.resolve("Scoty_Submenus_Mask")
    val iconDirectory = root.resolve("Scoty_SubMenus_Collection")
    val scanned =
      Vector(
        scanDirectory(maskDirectory, ButtonOverlayAssetKind.Mask),
        scanDirectory(iconDirectory, ButtonOverlayAssetKind.FullIcon)
      )
    val assets = scanned.flatMap(_.assets).sortBy(asset => (asset.kind.ordinal, asset.label.toLowerCase(Locale.ROOT), asset.path.toString))
    val diagnostics = scanned.flatMap(_.diagnostics)
    if assets.nonEmpty || Files.isDirectory(maskDirectory) || Files.isDirectory(iconDirectory) then
      ButtonOverlayAssetCatalog(assets, diagnostics)
    else
      scanDirectory(root, ButtonOverlayAssetKind.FullIcon)

  private def collectionRoot(path: Path): Option[Path] =
    val name = Option(path.getFileName).map(_.toString.toLowerCase(Locale.ROOT)).getOrElse("")
    val parent = Option(path.getParent)
    if name == "scoty_submenus_gen" || name == "scoty_submenus_mask" || name == "scoty_submenus_collection" then parent
    else Some(path)

  private def scanDirectory(directory: Path, kind: ButtonOverlayAssetKind): ButtonOverlayAssetCatalog =
    if !Files.isDirectory(directory) then ButtonOverlayAssetCatalog(Vector.empty, Vector.empty)
    else
      val stream = Files.list(directory)
      try
        val files =
          stream
            .iterator()
            .asScala
            .toVector
            .filter(path => Files.isRegularFile(path) && path.getFileName.toString.toLowerCase(Locale.ROOT).endsWith(".png"))
            .sortBy(_.getFileName.toString.toLowerCase(Locale.ROOT))
        val assets = Vector.newBuilder[ButtonOverlayAsset]
        val diagnostics = Vector.newBuilder[String]
        files.foreach { path =>
          try
            val bytes = Files.readAllBytes(path).toVector
            Sc4IconStrip.decodePng(bytes) match
              case Right(image) if Sc4IconStrip.isCanonical(image.getWidth, image.getHeight) =>
                assets += ButtonOverlayAsset(labelFrom(path, kind), path, kind, bytes)
              case Right(image) =>
                diagnostics += s"Ignored ${path.getFileName}: expected 176 x 44 PNG, found ${image.getWidth} x ${image.getHeight}"
              case Left(message) =>
                diagnostics += s"Ignored ${path.getFileName}: $message"
          catch
            case NonFatal(error) =>
              diagnostics += s"Ignored ${path.getFileName}: ${Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)}"
        }
        ButtonOverlayAssetCatalog(assets.result(), diagnostics.result())
      finally stream.close()

  private def labelFrom(path: Path, kind: ButtonOverlayAssetKind): String =
    val fileName = path.getFileName.toString
    val base = fileName.replaceFirst("(?i)\\.png$", "")
    val stripped =
      kind match
        case ButtonOverlayAssetKind.Mask =>
          base.replaceFirst("(?i)^scoty[_-]submn[_-]mask[_-]?", "")
        case ButtonOverlayAssetKind.FullIcon =>
          base
    val words =
      stripped
        .replaceAll("(?<=[A-Za-z])(?=\\d)", " ")
        .replace('_', ' ')
        .replace('-', ' ')
        .split("\\s+")
        .toVector
        .filter(_.nonEmpty)
    val label = if words.isEmpty then base else words.map(capitalize).mkString(" ")
    kind match
      case ButtonOverlayAssetKind.Mask     => s"$label Overlay"
      case ButtonOverlayAssetKind.FullIcon => label

  private def capitalize(value: String): String =
    if value.isEmpty then value
    else value.substring(0, 1).toUpperCase(Locale.ROOT) + value.substring(1)
end ButtonOverlayAssetCatalog
