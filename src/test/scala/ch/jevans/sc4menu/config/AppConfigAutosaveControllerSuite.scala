package ch.jevans.sc4menu.config

import ch.jevans.sc4menu.config.{AppConfig, AppConfigAutosaveController}

import java.util.concurrent.{CountDownLatch, TimeUnit}

class AppConfigAutosaveControllerSuite extends munit.FunSuite:
  test("flush saves the latest coalesced config") {
    var saved = Vector.empty[AppConfig]
    var changed = Vector.empty[AppConfig]
    val controller = AppConfigAutosaveController(
      AppConfig.Default,
      debounceMillis = 60_000L,
      saveConfig = (config, commit) =>
        if commit(() => saved :+= config) then Right(()) else Left("stale"),
      onConfigChanged = config => changed :+= config
    )
    try
      controller.updateUi(_.copy(mainDividerLocation = Some(410)))
      controller.updateUi(_.copy(mainDividerLocation = Some(420)))

      assertEquals(controller.flush(), Right(()))

      assertEquals(saved.map(_.ui.mainDividerLocation), Vector(Some(420)))
      assertEquals(changed.map(_.ui.mainDividerLocation), Vector(Some(410), Some(420)))
    finally
      controller.close()
  }

  test("no-op updates do not call change callback") {
    var changedCount = 0
    val controller = AppConfigAutosaveController(
      AppConfig.Default,
      debounceMillis = 60_000L,
      saveConfig = (_, commit) => if commit(() => ()) then Right(()) else Left("stale"),
      onConfigChanged = _ => changedCount += 1
    )
    try
      controller.update(identity)
      controller.updateUi(identity)

      assertEquals(changedCount, 0)
      assertEquals(controller.flush(), Right(()))
    finally
      controller.close()
  }

  test("debounced save runs on the controller scheduler") {
    val saved = CountDownLatch(1)
    @volatile var savedThreadName = ""
    val controller = AppConfigAutosaveController(
      AppConfig.Default,
      debounceMillis = 10L,
      saveConfig = (_, commit) =>
        if commit(() => ()) then
          savedThreadName = Thread.currentThread().getName
          saved.countDown()
          Right(())
        else Left("stale")
    )
    try
      controller.updateUi(_.copy(entryDetailsDividerLocation = Some(512)))

      assert(saved.await(2, TimeUnit.SECONDS), "Timed out waiting for debounced save")
      assert(savedThreadName.startsWith("sc4-config-autosave-"), savedThreadName)
    finally
      controller.close()
  }

  test("failed saves stay dirty for a later flush") {
    var attempts = 0
    val controller = AppConfigAutosaveController(
      AppConfig.Default,
      debounceMillis = 60_000L,
      saveConfig = (_, commit) =>
        attempts += 1
        if attempts == 1 then Left("boom")
        else if commit(() => ()) then Right(()) else Left("stale")
    )
    try
      controller.updateUi(_.copy(treeDetailsDividerLocation = Some(300)))

      assertEquals(controller.flush(), Left("boom"))
      assertEquals(controller.flush(), Right(()))
      assertEquals(attempts, 2)
    finally
      controller.close()
  }

  test("explicit guarded save commits a clean baseline and cancels pending passive saves") {
    var saved = Vector.empty[AppConfig]
    val controller = AppConfigAutosaveController(
      AppConfig.Default,
      debounceMillis = 60_000L,
      saveConfig = (config, commit) =>
        if commit(() => saved :+= config) then Right(()) else Left("stale")
    )
    try
      controller.updateUi(_.copy(mainDividerLocation = Some(410)))

      val explicitConfig = AppConfig.Default.copy(ui = AppConfig.Default.ui.copy(mainDividerLocation = Some(620)))
      assertEquals(controller.saveExplicit(explicitConfig), Right(()))

      assertEquals(controller.currentConfig.ui.mainDividerLocation, Some(620))
      assertEquals(controller.flush(), Right(()))
      assertEquals(saved, Vector(explicitConfig))
    finally
      controller.close()
  }

  test("late captured passive save cannot overwrite explicitly replaced settings") {
    val root = java.nio.file.Files.createTempDirectory("sc4-config-late-capture")
    val path = root.resolve("settings.properties")
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val result = new java.util.concurrent.atomic.AtomicReference[Either[String, Unit]]()
    val initial = AppConfig.Default
    val explicit = initial.copy(outputFolder = root.resolve("new-output"))
    val controller = AppConfigAutosaveController(initial, debounceMillis = 60000L,
      saveConfig = (c, commit) =>
        if c != explicit then
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS))
        AppConfigStore.saveGuarded(c, path)(commit))
    controller.updateUi(_.copy(mainDividerLocation = Some(411)))
    val thread = new Thread(() => result.set(controller.flush()))
    thread.start()
    try
      assert(entered.await(5, TimeUnit.SECONDS))
      assertEquals(controller.saveExplicit(explicit), Right(()))
      release.countDown()
      thread.join(5000)
      assert(!thread.isAlive)
      assertEquals(AppConfigStore.load(path).config.outputFolder, explicit.outputFolder)
      assert(result.get().isLeft)
    finally
      release.countDown()
      thread.join(5000)
      controller.close()
      java.nio.file.Files.deleteIfExists(path)
      java.nio.file.Files.deleteIfExists(root)
  }

  test("old failed completion cannot dirty a replaced clean baseline") {
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    var attempts = 0
    val controller = AppConfigAutosaveController(AppConfig.Default, debounceMillis = 60000L,
      saveConfig = (_, commit) =>
        attempts += 1
        if attempts == 1 then
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS))
          Left("old failure")
        else if commit(() => ()) then Right(()) else Left("stale"))
    controller.updateUi(_.copy(mainDividerLocation = Some(411)))
    val thread = new Thread(() => { controller.flush(); () })
    thread.start()
    try
      assert(entered.await(5, TimeUnit.SECONDS))
      assertEquals(controller.saveExplicit(AppConfig.Default), Right(()))
      release.countDown()
      thread.join(5000)
      assertEquals(controller.flush(), Right(()))
      assertEquals(attempts, 2)
    finally
      release.countDown()
      thread.join(5000)
      controller.close()
  }
