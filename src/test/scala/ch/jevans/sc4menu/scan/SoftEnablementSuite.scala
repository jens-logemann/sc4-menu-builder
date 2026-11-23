package ch.jevans.sc4menu.scan

import ch.jevans.sc4menu.scan.*

import java.nio.file.Path

class SoftEnablementSuite extends munit.FunSuite:
  test("soft toggle does not change the original plugin file model") {
    val file = PluginFile(
      path = Path.of("submenu.dat.disabled"),
      relativePath = Path.of("submenu.dat.disabled"),
      kind = PluginFileKind.Dat,
      state = PluginFileState.Disabled,
      sizeBytes = 42,
      modifiedMillis = 0
    )

    val toggled = SoftEnablement().toggle(file)

    assertEquals(file.state, PluginFileState.Disabled)
    assertEquals(toggled.effectiveState(file), PluginFileState.Enabled)
    assertEquals(
      toggled.pendingHardChanges(Vector(file)),
      Vector(PendingHardStateChange(file.path, PluginFileState.Disabled, PluginFileState.Enabled))
    )
  }
