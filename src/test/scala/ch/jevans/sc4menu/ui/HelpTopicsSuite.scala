package ch.jevans.sc4menu.ui

class HelpTopicsSuite extends munit.FunSuite:
  test("defines unique non-empty help topics") {
    val topics = HelpTopics.All

    assert(topics.nonEmpty)
    assertEquals(topics.map(_.id).distinct.size, topics.size)
    assert(HelpTopics.byId(HelpTopicIds.Welcome).nonEmpty)
  }

  test("resolves topic title and body text") {
    HelpTopics.All.foreach { topic =>
      assert(!topic.title.startsWith("!"), clue(topic.id))
      assert(!topic.body.startsWith("!"), clue(topic.id))
      assert(topic.title.trim.nonEmpty, clue(topic.id))
      assert(topic.body.contains("<p>") || topic.body.contains("<ul>"), clue(topic.id))
    }
  }
