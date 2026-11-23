package ch.jevans.sc4menu.ui

import javax.swing.{JComponent, JPanel, JPopupMenu}

class EntryFilterPopupRefreshSuite extends munit.FunSuite:
  test("synchronous cached or empty-row completion reopens after refresh returns") {
    var events = Vector.empty[String]
    val anchor = Anchor()
    val owner = EntryFilterPopupRefresh(_ => events :+= "show")
    SwingDispatch.onEdtAndWait {
      owner.request(anchor, JPopupMenu()) {
        events :+= "refresh"
        owner.rowsReady()
        events :+= "returned"
      }
    }
    flush()
    assertEquals(events, Vector("refresh", "returned", "show"))
  }

  test("deferred completion waits for publication and repeated notifications reopen once") {
    var shown = 0
    val owner = EntryFilterPopupRefresh(_ => shown += 1)
    SwingDispatch.onEdtAndWait { owner.request(Anchor(), JPopupMenu()) { () } }
    flush()
    assertEquals(shown, 0)
    SwingDispatch.onEdtAndWait { owner.rowsReady(); owner.rowsReady() }
    flush()
    assertEquals(shown, 1)
    SwingDispatch.onEdtAndWait { owner.rowsReady() }
    flush()
    assertEquals(shown, 1)
  }

  test("superseded or hidden anchors cannot reopen from an already queued completion") {
    val old = Anchor()
    val next = Anchor()
    var shown = Vector.empty[JComponent]
    val owner = EntryFilterPopupRefresh(anchor => shown :+= anchor)
    SwingDispatch.onEdtAndWait {
      owner.request(old, JPopupMenu()) { () }
      owner.rowsReady()
      owner.request(next, JPopupMenu()) { () }
    }
    flush()
    assertEquals(shown, Vector.empty)
    SwingDispatch.onEdtAndWait { owner.rowsReady(); next.showing = false }
    flush()
    assertEquals(shown, Vector.empty)
    SwingDispatch.onEdtAndWait {
      next.showing = true
      owner.request(next, JPopupMenu()) { owner.rowsReady() }
    }
    flush()
    assertEquals(shown, Vector(next))
  }

  test("refresh failure suppresses its queued reopen and a later request can recover") {
    var shown = 0
    val owner = EntryFilterPopupRefresh(_ => shown += 1)
    SwingDispatch.onEdtAndWait {
      intercept[IllegalStateException] {
        owner.request(Anchor(), JPopupMenu()) {
          owner.rowsReady()
          throw IllegalStateException("refresh rejected")
        }
      }
    }
    flush()
    assertEquals(shown, 0)
    SwingDispatch.onEdtAndWait { owner.request(Anchor(), JPopupMenu()) { owner.rowsReady() } }
    flush()
    assertEquals(shown, 1)
  }

  private def flush(): Unit = SwingDispatch.onEdtAndWait { () }
  private final class Anchor extends JPanel:
    var showing = true
    override def isShowing: Boolean = showing
