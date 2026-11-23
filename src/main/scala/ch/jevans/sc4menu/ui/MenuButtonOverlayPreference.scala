package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.IconBuilderPreferences
import ch.jevans.sc4menu.resource.{ButtonOverlayAsset, ButtonOverlayAssetKind}

import java.util.Locale

object MenuButtonOverlayPreference:
  def preferredMask(
      assets: Vector[ButtonOverlayAsset],
      preferredLabel: Option[String]
  ): Option[ButtonOverlayAsset] =
    val masks = assets.filter(_.kind == ButtonOverlayAssetKind.Mask)
    preferredLabel.flatMap { label =>
      findByLabel(masks, label).orElse(findByLabel(masks, IconBuilderPreferences.DefaultMenuButtonOverlayLabel))
    }

  private def findByLabel(
      assets: Vector[ButtonOverlayAsset],
      label: String
  ): Option[ButtonOverlayAsset] =
    val normalizedLabel = normalize(label)
    assets.find(asset => normalize(asset.label) == normalizedLabel)

  private def normalize(label: String): String =
    label.trim.toLowerCase(Locale.ROOT)
end MenuButtonOverlayPreference
