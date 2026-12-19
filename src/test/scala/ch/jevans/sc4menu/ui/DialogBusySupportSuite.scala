package ch.jevans.sc4menu.ui

import java.awt.Cursor
import javax.swing.{JButton, JLayeredPane, JPanel, JProgressBar}

class DialogBusySupportSuite extends munit.FunSuite:
  test("busy state reaches dialog content children and restores their cursors") {
    SwingDispatch.onEdtAndWait {
      val root = JPanel()
      val layered = JLayeredPane()
      val glass = JPanel()
      val content = JPanel()
      val child = JButton("Build Icon")
      val progress = JProgressBar()
      child.setCursor(Cursor.getPredefinedCursor(Cursor.HAND_CURSOR))
      content.add(child)
      root.add(content)

      DialogBusySupport.applyBusyState(root, layered, glass, content, Some(progress), busy = true)

      assertEquals(root.getCursor.getType, Cursor.WAIT_CURSOR)
      assertEquals(layered.getCursor.getType, Cursor.WAIT_CURSOR)
      assertEquals(glass.getCursor.getType, Cursor.WAIT_CURSOR)
      assertEquals(content.getCursor.getType, Cursor.WAIT_CURSOR)
      assertEquals(child.getCursor.getType, Cursor.WAIT_CURSOR)
      assert(progress.isVisible)
      assert(progress.isIndeterminate)

      DialogBusySupport.applyBusyState(root, layered, glass, content, Some(progress), busy = true)
      DialogBusySupport.applyBusyState(root, layered, glass, content, Some(progress), busy = false)

      assertEquals(child.getCursor.getType, Cursor.HAND_CURSOR)
      assert(!progress.isVisible)
      assert(!progress.isIndeterminate)
    }
  }

  test("busy cleanup is idempotent after restoring child cursors") {
    SwingDispatch.onEdtAndWait {
      val root = JPanel()
      val layered = JLayeredPane()
      val glass = JPanel()
      val content = JPanel()
      val child = JButton("Use Existing Icon")
      val progress = JProgressBar()
      child.setCursor(Cursor.getPredefinedCursor(Cursor.HAND_CURSOR))
      content.add(child)

      DialogBusySupport.applyBusyState(root, layered, glass, content, Some(progress), busy = true)
      DialogBusySupport.applyBusyState(root, layered, glass, content, Some(progress), busy = false)
      DialogBusySupport.applyBusyState(root, layered, glass, content, Some(progress), busy = false)

      assertEquals(child.getCursor.getType, Cursor.HAND_CURSOR)
      assert(!progress.isVisible)
      assert(!progress.isIndeterminate)
    }
  }

  test("busy activation does not capture inherited wait cursors as previous state") {
    SwingDispatch.onEdtAndWait {
      val root = JPanel()
      val layered = JLayeredPane()
      val glass = JPanel()
      val content = JPanel()
      val child = JButton("Use Existing Icon")
      val progress = JProgressBar()
      content.add(child)
      root.add(content)

      DialogBusySupport.applyBusyState(root, layered, glass, content, Some(progress), busy = true)
      DialogBusySupport.applyBusyState(root, layered, glass, content, Some(progress), busy = false)

      assertNotEquals(content.getCursor.getType, Cursor.WAIT_CURSOR)
      assertNotEquals(child.getCursor.getType, Cursor.WAIT_CURSOR)
      assert(!progress.isVisible)
      assert(!progress.isIndeterminate)
    }
  }
end DialogBusySupportSuite
