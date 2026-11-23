package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.i18n.I18n

import java.util.logging.Logger

class SettingsDialogSuite extends munit.FunSuite:
  test("invalid input and rejected save keep the dialog open; a corrected retry accepts before closing") {
    SwingDispatch.onEdtAndWait {
      var input: Either[String, AppConfig] = Left("invalid path")
      var allowSave = false
      var events = Vector.empty[String]
      var actions: SettingsDialogActions = null
      actions = SettingsDialogActions(
        false,
        () => input,
        (config, reload) => {
          assertEquals(config, AppConfig.Default)
          assert(reload)
          events :+= "save"
          allowSave
        },
        message => events :+= s"error:$message",
        () => { assert(actions.accepted); events :+= "close" },
        logger
      )
      actions.ok.doClick(0)
      assertEquals(events, Vector("error:invalid path"))
      assert(!actions.accepted)
      input = Right(AppConfig.Default)
      actions.ok.doClick(0)
      assertEquals(events, Vector("error:invalid path", "save"))
      assert(!actions.accepted)
      allowSave = true
      actions.ok.doClick(0)
      assert(actions.accepted)
      assertEquals(events, Vector("error:invalid path", "save", "save", "close"))
    }
  }

  test("cancel closes without reading or saving settings and remains unaccepted") {
    SwingDispatch.onEdtAndWait {
      var closed = 0
      val actions = SettingsDialogActions(
        false,
        () => fail("Cancel must not read the form"),
        (_, _) => fail("Cancel must not save"),
        _ => fail("Cancel must not validate"),
        () => closed += 1,
        logger
      )
      actions.cancel.doClick(0)
      assertEquals(closed, 1)
      assert(!actions.accepted)
    }
  }

  test("first-launch save suppresses reload while ordinary settings requests reload") {
    SwingDispatch.onEdtAndWait {
      for firstLaunch <- Vector(true, false) do
        var reloadRequested = Option.empty[Boolean]
        val actions = SettingsDialogActions(
          firstLaunch,
          () => Right(AppConfig.Default),
          (_, reload) => { reloadRequested = Some(reload); true },
          _ => fail("Valid settings must not report input error"),
          () => (),
          logger
        )
        actions.ok.doClick(0)
        assertEquals(reloadRequested, Some(!firstLaunch))
        assert(actions.accepted)
    }
  }

  test("settings buttons retain shared platform order, labels, accessibility and layout") {
    SwingDispatch.onEdtAndWait {
      val actions = SettingsDialogActions(false, () => Right(AppConfig.Default), (_, _) => false, _ => (), () => (), logger)
      assertEquals(actions.panel.getComponents.toVector, UiDialogSupport.orderedActionButtons(actions.ok, actions.cancel))
      assertEquals(actions.ok.getText, I18n.text("common.ok"))
      assertEquals(actions.cancel.getText, I18n.text("common.cancel"))
      assertEquals(actions.ok.getAccessibleContext.getAccessibleDescription, I18n.text("settings.ok.tooltip"))
      assertEquals(actions.cancel.getAccessibleContext.getAccessibleDescription, I18n.text("settings.cancel.tooltip"))
      assertEquals(actions.panel.getInsets, java.awt.Insets(0, 20, 18, 20))
    }
  }

  private val logger = Logger.getLogger("SettingsDialogSuite")
