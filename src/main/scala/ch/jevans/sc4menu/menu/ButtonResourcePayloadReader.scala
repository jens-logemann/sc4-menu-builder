package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPackageIndex, ImageResourceSnapshot}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.{PluginLoadOrder, ScanDiagnostic}

import scala.collection.mutable

object ButtonResourcePayloadReader:
  def readPayloads(
      facts: Vector[SubmenuPackageFacts],
      resourcePackages: Vector[DbpfPackageIndex]
  ): (ButtonTextResourcePayload, ButtonIconResourcePayload) =
    val requestedTextKeys = ButtonResourceResolver.requestedTextKeys(facts)
    val requestedIconInstanceIds = ButtonIconResolver.requestedIconInstanceIds(facts)
    if requestedTextKeys.isEmpty && requestedIconInstanceIds.isEmpty then
      ButtonTextResourcePayload(Map.empty, Vector.empty) -> ButtonIconResourcePayload(Vector.empty, Vector.empty)
    else
      readRequestedPayloads(resourcePackages, requestedTextKeys, requestedIconInstanceIds)

  private def readRequestedPayloads(
      packages: Vector[DbpfPackageIndex],
      requestedTextKeys: Set[TgiKey],
      requestedIconInstanceIds: Set[Int]
  ): (ButtonTextResourcePayload, ButtonIconResourcePayload) =
    val textDiagnostics = Vector.newBuilder[ScanDiagnostic]
    val imageDiagnostics = Vector.newBuilder[ScanDiagnostic]
    val texts = Map.newBuilder[TgiKey, String]
    val images = Vector.newBuilder[ImageResourceSnapshot]
    val exactPngTgis = requestedIconInstanceIds.map(iid => TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid))

    packages.sortBy(packageIndex => PluginLoadOrder.sortKey(packageIndex.file.relativePath)).foreach { packageIndex =>
      val targets = resourceTargets(packageIndex, requestedTextKeys, requestedIconInstanceIds, exactPngTgis)
      if targets.nonEmpty then
        DbpfIndexReader.readTextAndImageResources(packageIndex.file.path, targets.textTgis, targets.imageTgis) match
          case Right(snapshots) =>
            snapshots.failures.foreach { failure =>
              if ResourceKind.fromTgi(failure.entryTgi) == ResourceKind.LText then
                textDiagnostics += failure.diagnostic(packageIndex.file.path)
              else imageDiagnostics += failure.diagnostic(packageIndex.file.path)
            }
            snapshots.ltexts.foreach(text => texts += text.entryTgi -> text.text)
            snapshots.images.foreach(images += _)
          case Left(diagnostic) =>
            if targets.textTgis.nonEmpty then textDiagnostics += diagnostic
            if targets.imageTgis.nonEmpty then imageDiagnostics += diagnostic
    }

    ButtonTextResourcePayload(texts.result(), textDiagnostics.result()) ->
      ButtonIconResourcePayload(images.result(), imageDiagnostics.result())

  private def resourceTargets(
      packageIndex: DbpfPackageIndex,
      requestedTextKeys: Set[TgiKey],
      requestedIconInstanceIds: Set[Int],
      exactPngTgis: Set[TgiKey]
  ): ResourceTargets =
    val textTargets = mutable.Set.empty[TgiKey]
    val imageTargets = mutable.Set.empty[TgiKey]
    packageIndex.index.entries.foreach { entry =>
      entry.kind match
        case ResourceKind.LText =>
          if requestedTextKeys.contains(entry.tgi) then textTargets += entry.tgi
        case ResourceKind.PngImage | ResourceKind.FshImage =>
          if exactPngTgis.contains(entry.tgi) || requestedIconInstanceIds.contains(entry.tgi.iid) then
            imageTargets += entry.tgi
        case _ => ()
    }
    ResourceTargets(textTargets.toSet, imageTargets.toSet)

  private final case class ResourceTargets(textTgis: Set[TgiKey], imageTgis: Set[TgiKey]):
    def nonEmpty: Boolean = textTgis.nonEmpty || imageTgis.nonEmpty
