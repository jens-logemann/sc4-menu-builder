package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.workspace.{LocaleDatSnapshotRefresh, MenuBuilderSnapshot}

import java.util.logging.{Level, Logger}
import javax.swing.SwingWorker

final class LocaleDatRefreshWorker(
    logger: Logger,
    beginBusy: String => MainWindowBusyOperation
):
  def refresh(
      current: MenuBuilderSnapshot,
      nextConfig: AppConfig,
      isCurrent: () => Boolean,
      applyRefreshedSnapshot: MenuBuilderSnapshot => Unit
  ): Unit =
    logger.info(
      s"Refreshing locale DAT without full snapshot reload; " +
        s"locale=${nextConfig.localeDatFile.getOrElse("not configured")}"
    )
    val operation = beginBusy(I18n.text("startup.status.refreshingLocaleResources"))
    val worker = new SwingWorker[MenuBuilderSnapshot, String]:
      override def doInBackground(): MenuBuilderSnapshot =
        LocaleDatSnapshotRefresh.refresh(current, nextConfig, message => publish(message))

      override def process(chunks: java.util.List[String]): Unit =
        if !chunks.isEmpty then operation.update(chunks.get(chunks.size() - 1))

      override def done(): Unit =
        var finishMessage: Option[String] = None
        try
          if !isCurrent() then logger.fine("Ignoring stale locale DAT refresh result")
          else
            val refreshed = get()
            applyRefreshedSnapshot(refreshed)
            finishMessage = Some(I18n.text("startup.status.localeResourcesRefreshed"))
        catch
          case error: Exception =>
            val root = Option(error.getCause).getOrElse(error)
            logger.log(Level.SEVERE, "Locale DAT refresh failed", root)
            finishMessage = Some(
              I18n.text(
                "startup.status.localeRefreshFailed",
                Option(root.getMessage).getOrElse(root.getClass.getSimpleName)
              )
            )
        finally
          finishMessage match
            case Some(message) if isCurrent() => operation.finish(message)
            case _                            => operation.finish()

    worker.execute()
