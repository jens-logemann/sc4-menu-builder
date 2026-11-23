package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

enum ExportPreviewRefreshScope:
  case Disabled
  case PreviewOnly
  case OutputHealth
  case DeepHealth

  def refreshes: Boolean =
    this != Disabled

  def evaluatesOutputHealth: Boolean =
    this == OutputHealth || this == DeepHealth

  def requiresPluginHealth: Boolean =
    this == DeepHealth

  def deepHealth: Boolean =
    this == DeepHealth

  def stageMessage: String =
    this match
      case Disabled    => ""
      case PreviewOnly => I18n.text("refresh.stage.exportPreview")
      case OutputHealth => I18n.text("refresh.stage.exportPreview")
      case DeepHealth  => I18n.text("refresh.stage.exportPreview")

object ExportPreviewRefreshScope:
  def fromFlags(refreshExportPreview: Boolean, refreshDeepHealth: Boolean): ExportPreviewRefreshScope =
    if !refreshExportPreview then Disabled
    else if refreshDeepHealth then DeepHealth
    else PreviewOnly
