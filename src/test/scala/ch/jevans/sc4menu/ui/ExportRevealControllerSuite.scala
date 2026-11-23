package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.model.TgiKey
import ExportRevealController.Outcome

class ExportRevealControllerSuite extends munit.FunSuite:
  private val entry = ExportEntryFocus(None, TgiKey(1, 2, 3), "entry", Vector("preferred"))
  private val otherEntry = entry.copy(targetTgi = TgiKey(1, 2, 4), label = "other")
  private val button = ExportButtonFocus(TgiKey(5, 6, 7), "button")
  private val otherButton = button.copy(buttonTgi = TgiKey(5, 6, 8), label = "other")

  private class Fixture extends ExportRevealController.Host:
    val controller = ExportRevealController(this)
    var events = Vector.empty[String]
    var outcomes = Vector.empty[Outcome]
    var visibleEntries = Vector.empty[ExportEntryFocus]
    var visibleButtons = Vector.empty[ExportButtonFocus]
    var selectedEntries = Vector.empty[Vector[ExportEntryFocus]]
    var selectedButtons = Vector.empty[Vector[ExportButtonFocus]]
    var preferred = false
    var analysis = false
    var onParent: () => Unit = () => ()
    var onBroadEntries: () => Unit = () => ()
    var onBroadButtons: () => Unit = () => ()
    var onReport: Outcome => Unit = _ => ()
    def prepareEntryReveal(): Unit = events :+= "prepare"
    def selectEntries(targets: Vector[ExportEntryFocus]): Boolean =
      events :+= "select entries"
      if ExportRevealVisibilitySupport.allTargetsVisible(targets, visibleEntries)(_ == _) then
        selectedEntries :+= targets
        true
      else false
    def selectPreferredParent(targets: Vector[ExportEntryFocus]): Boolean =
      events :+= "parent"
      onParent()
      preferred
    def entryAnalysisReady: Boolean =
      events :+= "analysis"
      analysis
    def revealBroadEntries(targets: Vector[ExportEntryFocus]): Unit =
      events :+= "broad entries"
      onBroadEntries()
    def selectButtons(targets: Vector[ExportButtonFocus]): Boolean =
      events :+= "select buttons"
      if ExportRevealVisibilitySupport.allTargetsVisible(targets, visibleButtons)(_ == _) then
        selectedButtons :+= targets
        true
      else false
    def revealBroadButtons(targets: Vector[ExportButtonFocus]): Unit =
      events :+= "broad buttons"
      onBroadButtons()
    def report(outcome: Outcome): Unit =
      outcomes :+= outcome
      onReport(outcome)

  test("immediate entry selection normalizes targets and clears before reporting") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.visibleEntries = Vector(entry)
      f.onReport = _ => require(!f.controller.entriesReady())
      f.controller.requestEntries(Vector(entry, entry))
      require(f.events == Vector("prepare", "select entries"))
      require(f.selectedEntries == Vector(Vector(entry)))
      require(f.outcomes == Vector(Outcome.EntryShown(Vector(entry))))
    }
  }

  test("empty requests preserve outstanding navigation without effects") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.preferred = true
      f.controller.requestEntries(Vector(entry))
      val events = f.events
      f.controller.requestEntries(Vector.empty)
      f.controller.requestButtons(Vector.empty)
      require(f.events == events)
      f.visibleEntries = Vector(entry)
      require(f.controller.entriesReady())
    }
  }

  test("partial entry visibility cannot select a subset before preferred-parent fallback") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.visibleEntries = Vector(entry)
      f.preferred = true
      f.controller.requestEntries(Vector(entry, otherEntry))
      require(f.selectedEntries.isEmpty)
      require(f.events == Vector("prepare", "select entries", "parent"))
      require(f.outcomes == Vector(Outcome.EntryResolvingMenu(Vector(entry, otherEntry))))
    }
  }

  test("preferred parent synchronous rows completion sees the attempt before tree callback") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.preferred = true
      f.analysis = true
      f.onParent = () =>
        f.visibleEntries = Vector(entry)
        require(f.controller.entriesReady())
      f.controller.requestEntries(Vector(entry))
      require(f.events == Vector("prepare", "select entries", "parent", "select entries"))
      require(f.outcomes == Vector(Outcome.EntryShown(Vector(entry))))
      require(!f.controller.entriesReady())
    }
  }

  test("synchronous preferred miss starts broad reveal without obsolete resolving-menu report") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.preferred = true
      f.analysis = true
      f.onParent = () => require(!f.controller.entriesReady())
      f.controller.requestEntries(Vector(entry))
      require(f.events == Vector("prepare", "select entries", "parent", "select entries", "analysis", "broad entries"))
      require(f.outcomes.isEmpty)
      f.visibleEntries = Vector(entry)
      require(f.controller.entriesReady())
      require(f.outcomes == Vector(Outcome.EntryShown(Vector(entry))))
    }
  }

  test("unavailable analysis holds preferred request, then broad miss terminates once") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.preferred = true
      f.controller.requestEntries(Vector(entry))
      require(!f.controller.entriesReady())
      require(!f.events.contains("broad entries"))
      f.analysis = true
      require(!f.controller.entriesReady())
      require(f.events.count(_ == "broad entries") == 1)
      require(!f.controller.entriesReady())
      val events = f.events
      require(!f.controller.entriesReady())
      require(f.events == events)
      require(f.outcomes.last == Outcome.EntryUnavailable(Vector(entry)))
    }
  }

  test("absent preferred parent starts one broad reveal and waits for analysis") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.controller.requestEntries(Vector(entry))
      require(f.events == Vector("prepare", "select entries", "parent", "broad entries"))
      require(!f.controller.entriesReady())
      require(f.outcomes.isEmpty)
      f.analysis = true
      f.onReport = _ => require(!f.controller.entriesReady())
      require(!f.controller.entriesReady())
      require(f.outcomes == Vector(Outcome.EntryUnavailable(Vector(entry))))
      require(f.events.count(_ == "broad entries") == 1)
    }
  }

  test("broad entry rendering can synchronously complete before request returns") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.onBroadEntries = () =>
        f.visibleEntries = Vector(entry)
        require(f.controller.entriesReady())
      f.controller.requestEntries(Vector(entry))
      require(f.outcomes == Vector(Outcome.EntryShown(Vector(entry))))
      require(!f.controller.entriesReady())
    }
  }

  test("new entry request replaces pending targets and preferred-attempt state") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.preferred = true
      f.controller.requestEntries(Vector(entry))
      f.preferred = false
      f.controller.requestEntries(Vector(otherEntry))
      f.visibleEntries = Vector(entry, otherEntry)
      require(f.controller.entriesReady())
      require(f.selectedEntries == Vector(Vector(otherEntry)))
      require(f.outcomes.last == Outcome.EntryShown(Vector(otherEntry)))
    }
  }

  test("pending entry navigation survives repeated loading-without-analysis notifications") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.controller.requestEntries(Vector(entry))
      (1 to 3).foreach(_ => require(!f.controller.entriesReady()))
      f.visibleEntries = Vector(entry)
      require(f.controller.entriesReady())
      require(f.events.count(_ == "broad entries") == 1)
    }
  }

  test("immediate button selection normalizes and clears before report") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.visibleButtons = Vector(button)
      f.onReport = _ => require(!f.controller.buttonsReady())
      f.controller.requestButtons(Vector(button, button))
      require(f.events == Vector("select buttons"))
      require(f.selectedButtons == Vector(Vector(button)))
      require(f.outcomes == Vector(Outcome.ButtonShown(Vector(button))))
    }
  }

  for available <- Vector(false, true) do
    test(s"button reconstruction completes once with available=$available") {
      SwingDispatch.onEdtAndWait {
        val f = new Fixture
        f.controller.requestButtons(Vector(button, otherButton))
        require(f.events == Vector("select buttons", "broad buttons"))
        f.visibleButtons = if available then Vector(button, otherButton) else Vector(button)
        require(f.controller.buttonsReady() == available)
        val events = f.events
        require(!f.controller.buttonsReady())
        require(f.events == events)
        require(f.outcomes == Vector(if available then Outcome.ButtonShown(Vector(button, otherButton))
          else Outcome.ButtonUnavailable(Vector(button, otherButton))))
        require(f.selectedButtons.nonEmpty == available)
      }
    }

  test("button broad rendering can synchronously settle and entry/button requests stay independent") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.controller.requestEntries(Vector(entry))
      f.onBroadButtons = () =>
        f.visibleButtons = Vector(button)
        require(f.controller.buttonsReady())
      f.controller.requestButtons(Vector(button))
      require(f.outcomes == Vector(Outcome.ButtonShown(Vector(button))))
      f.visibleEntries = Vector(entry)
      require(f.controller.entriesReady())
      require(f.outcomes.last == Outcome.EntryShown(Vector(entry)))
    }
  }

  test("new button request replaces pending targets") {
    SwingDispatch.onEdtAndWait {
      val f = new Fixture
      f.controller.requestButtons(Vector(button))
      f.controller.requestButtons(Vector(otherButton))
      f.visibleButtons = Vector(button, otherButton)
      require(f.controller.buttonsReady())
      require(f.selectedButtons == Vector(Vector(otherButton)))
    }
  }

  test("lifecycle commands reject mutation outside EDT") {
    val f = new Fixture
    intercept[IllegalArgumentException](f.controller.requestEntries(Vector(entry)))
    intercept[IllegalArgumentException](f.controller.entriesReady())
    intercept[IllegalArgumentException](f.controller.requestButtons(Vector(button)))
    intercept[IllegalArgumentException](f.controller.buttonsReady())
    assert(f.events.isEmpty)
  }
