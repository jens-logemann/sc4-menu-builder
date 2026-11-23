package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

/** Raw source context; editing intent is preserved and never traversed by rebuild callbacks. */
final case class CacheRebuildContext(snapshot: Option[MenuBuilderSnapshot], generation: Long, config: AppConfig):
  def matches(current: CacheRebuildContext): Boolean =
    val sameSnapshot = (snapshot, current.snapshot) match
      case (None, None) => true
      case (Some(a), Some(b)) => a eq b
      case _ => false
    val other = current.config
    sameSnapshot && generation == current.generation && config.pluginsFolder == other.pluginsFolder &&
      config.includeDisabledFiles == other.includeDisabledFiles && config.gameDataFolder == other.gameDataFolder &&
      config.localeDatFile == other.localeDatFile && config.outputFolder == other.outputFolder &&
      config.canonicalTreeSourceFolder == other.canonicalTreeSourceFolder && config.buttonOverlaySourceFolder == other.buttonOverlaySourceFolder
