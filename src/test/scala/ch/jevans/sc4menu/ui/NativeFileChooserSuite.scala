package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.NativeFileChooser

import java.nio.file.Files

class NativeFileChooserSuite extends munit.FunSuite:
  test("file type matching is case-insensitive and strips leading dots") {
    val fileType = NativeFileChooser.FileType("Images", Vector(".PNG", "jpg"))

    assert(fileType.accepts("Icon.PNG"))
    assert(fileType.accepts("preview.jpg"))
    assert(!fileType.accepts("preview.jpeg"))
  }

  test("predefined image filters cover expected source formats") {
    assert(NativeFileChooser.ImageFiles.accepts("source.png"))
    assert(NativeFileChooser.ImageFiles.accepts("source.jpeg"))
    assert(NativeFileChooser.ImageFiles.accepts("source.bmp"))
    assert(!NativeFileChooser.ImageFiles.accepts("source.dat"))
  }

  test("save selections require tool confirmation only when chooser did not already confirm overwrite") {
    val file = Files.createTempFile("sc4-menu-save-selection", ".dat")
    val missing = file.resolveSibling(file.getFileName.toString + ".missing")
    try
      assert(NativeFileChooser.SaveSelection(file, overwriteConfirmedByChooser = false).requiresToolOverwriteConfirmation)
      assert(!NativeFileChooser.SaveSelection(file, overwriteConfirmedByChooser = true).requiresToolOverwriteConfirmation)
      assert(!NativeFileChooser.SaveSelection(missing, overwriteConfirmedByChooser = false).requiresToolOverwriteConfirmation)
    finally Files.deleteIfExists(file)
  }

  test("native save chooser is used only where overwrite confirmation can be accounted for") {
    assert(NativeFileChooser.useNativeSaveDialog("Mac OS X"))
    assert(NativeFileChooser.useNativeSaveDialog("macOS"))
    assert(!NativeFileChooser.useNativeSaveDialog("Windows 11"))
    assert(!NativeFileChooser.useNativeSaveDialog("Linux"))
  }

  test("native overwrite confirmation is considered handled only on macOS") {
    assert(NativeFileChooser.nativeSaveDialogConfirmsOverwrite("Mac OS X"))
    assert(!NativeFileChooser.nativeSaveDialogConfirmsOverwrite("Windows 11"))
  }
end NativeFileChooserSuite
