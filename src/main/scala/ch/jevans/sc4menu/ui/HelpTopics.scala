package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

final case class HelpTopic(id: String, titleKey: String, bodyKey: String):
  def title: String = I18n.text(titleKey)
  def body: String = I18n.text(bodyKey)

object HelpTopicIds:
  val Welcome = "welcome"
  val Setup = "setup"
  val CanonicalTree = "canonical-tree"
  val Entries = "entries"
  val ManagedChanges = "managed-changes"
  val Export = "export"
  val Health = "health"
  val Buttons = "buttons"
  val DisplayResources = "display-resources"
  val Diagnostics = "diagnostics"
  val Limits = "limits"

object HelpTopics:
  val FirstLaunchWizardIntroSequence: Vector[String] =
    Vector(
      HelpTopicIds.Welcome,
      HelpTopicIds.Setup
    )

  val PostSetupSequence: Vector[String] =
    Vector(
      HelpTopicIds.CanonicalTree,
      HelpTopicIds.Entries
    )

  val FirstLaunchWizardSequence: Vector[String] =
    FirstLaunchWizardIntroSequence ++ PostSetupSequence

  val StartupSequence: Vector[String] =
    FirstLaunchWizardSequence

  val All: Vector[HelpTopic] =
    Vector(
      topic(HelpTopicIds.Welcome),
      topic(HelpTopicIds.Setup),
      topic(HelpTopicIds.CanonicalTree),
      topic(HelpTopicIds.Entries),
      topic(HelpTopicIds.ManagedChanges),
      topic(HelpTopicIds.Export),
      topic(HelpTopicIds.Health),
      topic(HelpTopicIds.Buttons),
      topic(HelpTopicIds.DisplayResources),
      topic(HelpTopicIds.Diagnostics),
      topic(HelpTopicIds.Limits)
    )

  private val ById: Map[String, HelpTopic] =
    All.map(topic => topic.id -> topic).toMap

  def byId(id: String): Option[HelpTopic] =
    ById.get(id)

  def topicOrWelcome(id: String): HelpTopic =
    byId(id).getOrElse(ById(HelpTopicIds.Welcome))

  private def topic(id: String): HelpTopic =
    HelpTopic(
      id = id,
      titleKey = s"help.topic.$id.title",
      bodyKey = s"help.topic.$id.body"
    )
