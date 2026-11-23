package ch.jevans.sc4menu.testing

import ch.jevans.sc4menu.scan.{PluginScanResult, PluginScanner}

import java.nio.file.Path

private[sc4menu] object PluginScannerForTest:
  def scanLike(root: Path): PluginScanResult =
    PluginScanner().scan(root, includeDisabled = true)
end PluginScannerForTest
