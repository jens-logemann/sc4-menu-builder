package ch.jevans.sc4menu.ui

import javax.swing.SwingUtilities
import scala.collection.mutable.ArrayBuffer

class HelpOnboardingControllerSuite extends munit.FunSuite:
  test("startup sequence keeps Welcome, First Setup, Canonical Tree, and Entries in one guided dialog") {
    val shown = ArrayBuffer.empty[Vector[String]]
    var ownerShowing = false
    val controller = HelpOnboardingController(
      owner = null,
      isDismissed = _ => false,
      dismissTopic = _ => (),
      openHelp = _ => (),
      isOwnerShowingOverride = Some(() => ownerShowing),
      showTopicsOverride = Some(topics => shown += topics.map(_.id))
    )

    controller.showIfNeeded(HelpTopicIds.Entries)
    controller.showSequenceIfNeeded(HelpTopics.StartupSequence)
    ownerShowing = true
    controller.showIfNeeded(HelpTopicIds.Export)
    flushEdt(10)

    assertEquals(
      shown.toVector,
      Vector(
        Vector(HelpTopicIds.Welcome, HelpTopicIds.Setup, HelpTopicIds.CanonicalTree, HelpTopicIds.Entries),
        Vector(HelpTopicIds.Export)
      )
    )
  }

  test("startup sequence skips dismissed topics without disturbing remaining order") {
    val shown = ArrayBuffer.empty[Vector[String]]
    val controller = HelpOnboardingController(
      owner = null,
      isDismissed = _ == HelpTopicIds.CanonicalTree,
      dismissTopic = _ => (),
      openHelp = _ => (),
      isOwnerShowingOverride = Some(() => true),
      showTopicsOverride = Some(topics => shown += topics.map(_.id))
    )

    controller.showSequenceIfNeeded(HelpTopics.StartupSequence)
    flushEdt(4)

    assertEquals(shown.toVector, Vector(Vector(HelpTopicIds.Welcome, HelpTopicIds.Setup, HelpTopicIds.Entries)))
  }

  test("startup sequence includes First Setup before Canonical Tree") {
    assertEquals(
      HelpTopics.StartupSequence,
      Vector(HelpTopicIds.Welcome, HelpTopicIds.Setup, HelpTopicIds.CanonicalTree, HelpTopicIds.Entries)
    )
  }

  test("first-launch wizard places canonical and entries help after settings") {
    val pageIds = FirstLaunchWizardDialog.Page.sequence.map {
      case FirstLaunchWizardDialog.Page.Help(topic) => topic.id
      case FirstLaunchWizardDialog.Page.Settings    => "settings"
    }

    assertEquals(
      pageIds,
      Vector(HelpTopicIds.Welcome, HelpTopicIds.Setup, "settings", HelpTopicIds.CanonicalTree, HelpTopicIds.Entries)
    )
    assertEquals(
      FirstLaunchWizardDialog.Page.helpTopics.collect {
        case FirstLaunchWizardDialog.Page.Help(topic) => topic.id
      },
      HelpTopics.FirstLaunchWizardSequence
    )
  }

  test("topics shown by the first-launch wizard are claimed for this session") {
    val shown = ArrayBuffer.empty[Vector[String]]
    val controller = HelpOnboardingController(
      owner = null,
      isDismissed = _ => false,
      dismissTopic = _ => (),
      openHelp = _ => (),
      isOwnerShowingOverride = Some(() => true),
      showTopicsOverride = Some(topics => shown += topics.map(_.id))
    )

    controller.claimShown(HelpTopics.FirstLaunchWizardSequence)
    controller.showIfNeeded(HelpTopicIds.Entries)
    controller.showSequenceIfNeeded(HelpTopics.StartupSequence)
    controller.showIfNeeded(HelpTopicIds.Export)
    flushEdt(6)

    assertEquals(shown.toVector, Vector(Vector(HelpTopicIds.Export)))
  }

  test("multi-page onboarding dismissal selection applies to the whole sequence") {
    val selection = HelpOnboardingDismissalSelection(Vector(
      HelpTopicIds.Welcome,
      HelpTopicIds.Setup,
      HelpTopicIds.Entries
    ))

    selection.remember(HelpTopicIds.Setup, selected = true)

    assertEquals(
      selection.selectedTopicIds,
      Set(HelpTopicIds.Welcome, HelpTopicIds.Setup, HelpTopicIds.Entries)
    )
    assert(selection.isSelected(HelpTopicIds.Welcome))
    assert(selection.isSelected(HelpTopicIds.Entries))

    selection.remember(HelpTopicIds.Entries, selected = false)

    assertEquals(selection.selectedTopicIds, Set.empty[String])
  }

  test("single-page onboarding dismissal selection remains topic-specific") {
    val selection = HelpOnboardingDismissalSelection(Vector(HelpTopicIds.Export))

    selection.remember(HelpTopicIds.Export, selected = true)

    assertEquals(selection.selectedTopicIds, Set(HelpTopicIds.Export))
    assert(selection.isSelected(HelpTopicIds.Export))

    selection.remember(HelpTopicIds.Export, selected = false)

    assertEquals(selection.selectedTopicIds, Set.empty[String])
  }

  private def flushEdt(times: Int): Unit =
    (1 to times).foreach(_ => SwingUtilities.invokeAndWait(() => ()))
end HelpOnboardingControllerSuite
