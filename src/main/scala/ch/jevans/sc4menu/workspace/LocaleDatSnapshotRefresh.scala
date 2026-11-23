package ch.jevans.sc4menu.workspace

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.scan.CoreGameScanner

import scala.concurrent.duration.Duration

object LocaleDatSnapshotRefresh:
  def canRefreshLocaleOnly(previous: AppConfig, next: AppConfig): Boolean =
    previous.copy(
      uiLanguageTag = next.uiLanguageTag,
      localeDatFile = next.localeDatFile
    ) == next

  def refresh(
      snapshot: MenuBuilderSnapshot,
      nextConfig: AppConfig,
      progress: String => Unit = _ => ()
  ): MenuBuilderSnapshot =
    progress(I18n.text("startup.status.scanningLocaleResources"))
    val scan = CoreGameScanner().scanLocale(nextConfig.localeDatFile)
    snapshot.copy(
      config = nextConfig,
      localeScan = scan,
      elapsed = Duration.Zero,
      phaseTimings = Vector.empty
    )
