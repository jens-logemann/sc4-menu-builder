package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.util.OutputWriteAdmission
import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdit, ManagedDisplayResourceEdits}
import ch.jevans.sc4menu.menu.{
  GeneratedEntryAlias,
  GeneratedMenuButton,
  MenuButtonExportPlan,
  MenuEntryRef,
  MenuExportPlan,
  MenuExportWriteFailure,
  MenuExportWriteOptions,
  MenuExportWriteResult,
  MenuExportWriteScope,
  MenuExportWriter
}

import java.awt.Dimension
import java.nio.file.{Files, Path}
import java.util.logging.{Level, Logger}
import javax.swing.*
import scala.util.control.NonFatal

final class ExportWriteController(
    owner: JFrame,
    outputFolder: () => Path,
    captureSources: () => ExportWriteSources,
    entryLabel: MenuEntryRef => String,
    parentLabel: String => String,
    onWritten: ExportWriteCompletion => Unit,
    busy: MainWindowBusyController,
    logger: Logger,
    interactions: Option[ExportWriteInteractions] = None,
    writeDispatcher: Option[ExportWriteRequest => Unit] = None,
    canWrite: () => Boolean = () => true,
    isOpen: () => Boolean = () => true,
    busySlot: Option[MainWindowBusySlot] = None
):
  private val defaultFileName = "sc4-menu-builder-patches.dat"
  private val writeInteractions = interactions.getOrElse(
    ExportWriteInteractions(
      chooseOutputFile,
      confirmOverwrite,
      confirmManagedOutputWrite,
      (title, message, messageType, action) => showTextDialog(title, message, messageType, action)
    )
  )
  private val writeBusy = busySlot.getOrElse(MainWindowBusySlot(message => busy.begin(message)))
  private val writeWorker = ExportWriteWorker[Either[MenuExportWriteFailure, ExportWriteCompletion]](writeBusy, logger, isOpen)

  def retire(): Unit = writeWorker.retire()

  private val dispatchWrite = writeDispatcher.getOrElse(dispatchWriteRequest)

  def write(
      plan: MenuExportPlan,
      buttonPlan: MenuButtonExportPlan = MenuButtonExportPlan.Empty,
      resourceEdits: Vector[ManagedDisplayResourceEdit] = Vector.empty,
      generatedButtons: Vector[GeneratedMenuButton] = Vector.empty,
      generatedAliases: Vector[GeneratedEntryAlias] = Vector.empty,
      afterWrite: Path => Vector[String] = _ => Vector.empty,
      repairAction: MenuExportWriteFailure => Option[ExportWriteFailureAction] = _ => None
  ): Unit =
    SwingDispatch.onEdtAndWait {
      writeWorker.withAdmission { isCurrent =>
        def run(): Unit =
          if !(isCurrent() && canWrite()) then return
          val sources = captureSources()
          val validation = MenuExportWriter.validate(
            plan,
            validationOptions(sources),
            ManagedDisplayResourceEdits.toPlan(resourceEdits),
            buttonPlan,
            generatedButtons,
            generatedAliases
          )
          if !isCurrent() || !canWrite() then return
          if validation.nonEmpty then
            showWriteFailure(
              I18n.text("exportWrite.title.dbpfExport"),
              MenuExportWriteFailure(validation),
              JOptionPane.WARNING_MESSAGE,
              repairAction,
              isCurrent
            )
            return

          writeInteractions.chooseOutputFile().foreach { selection =>
            val output = selection.path
            if !(isCurrent() && canWrite()) then ()
            else if !ManagedExportOutputPathPolicy.accepts(outputFolder(), output) then
              showMessages(
                I18n.text("exportWrite.title.writeDbpfPackage"),
                Vector(I18n.text("about.safety.text"), output.toString),
                JOptionPane.WARNING_MESSAGE
              )
            else if (!selection.requiresToolOverwriteConfirmation || writeInteractions.confirmOverwrite(output, plan, buttonPlan, resourceEdits, generatedButtons, generatedAliases)) && (isCurrent() && canWrite()) then
              dispatchWrite(ExportWriteRequest(plan, buttonPlan, resourceEdits, generatedButtons, generatedAliases, output, afterWrite, I18n.text("exportWrite.title.dbpfExport"), repairAction, sources))
          }

        run()
      }
    }

  def writeManagedOutput(
      plan: MenuExportPlan,
      buttonPlan: MenuButtonExportPlan = MenuButtonExportPlan.Empty,
      output: Path,
      resourceEdits: Vector[ManagedDisplayResourceEdit] = Vector.empty,
      generatedButtons: Vector[GeneratedMenuButton] = Vector.empty,
      generatedAliases: Vector[GeneratedEntryAlias] = Vector.empty,
      afterWrite: Path => Vector[String] = _ => Vector.empty,
      repairAction: MenuExportWriteFailure => Option[ExportWriteFailureAction] = _ => None
  ): Unit =
    SwingDispatch.onEdtAndWait {
      writeWorker.withAdmission { isCurrent =>
        def run(): Unit =
          if !(isCurrent() && canWrite()) then return
          val sources = captureSources()
          val validation = MenuExportWriter.validate(
            plan,
            validationOptions(sources),
            ManagedDisplayResourceEdits.toPlan(resourceEdits),
            buttonPlan,
            generatedButtons,
            generatedAliases
          )
          if !isCurrent() || !canWrite() then return
          if validation.nonEmpty then
            showWriteFailure(
              I18n.text("exportWrite.title.repairManagedOutput"),
              MenuExportWriteFailure(validation),
              JOptionPane.WARNING_MESSAGE,
              repairAction,
              isCurrent
            )
            return

          if (isCurrent() && canWrite()) && writeInteractions.confirmManagedOutputWrite(output, plan, buttonPlan, resourceEdits, generatedButtons, generatedAliases) && (isCurrent() && canWrite()) then
            dispatchWrite(ExportWriteRequest(plan, buttonPlan, resourceEdits, generatedButtons, generatedAliases, output, afterWrite, I18n.text("exportWrite.title.repairManagedOutput"), repairAction, sources))

        run()
      }
    }

  private def chooseOutputFile(): Option[NativeFileChooser.SaveSelection] =
    val folder = outputFolder()
    NativeFileChooser.saveFileSelection(
      owner,
      I18n.text("exportWrite.title.writeDbpfPackage"),
      folder.resolve(defaultFileName),
      Some(NativeFileChooser.DbpfPackages)
    )

  private def confirmOverwrite(
      output: Path,
      plan: MenuExportPlan,
      buttonPlan: MenuButtonExportPlan,
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      generatedButtons: Vector[GeneratedMenuButton],
      generatedAliases: Vector[GeneratedEntryAlias]
  ): Boolean =
    val emptyWarning =
      if plan.targets.isEmpty && buttonPlan.targets.isEmpty && resourceEdits.isEmpty && generatedButtons.isEmpty && generatedAliases.isEmpty then
        I18n.text("exportWrite.confirm.emptyOverwriteWarning")
      else ""
    val message = I18n.text("exportWrite.confirm.overwrite", output, emptyWarning)
    JOptionPane.showConfirmDialog(
      owner,
      message,
      I18n.text("exportWrite.title.writeDbpfPackage"),
      JOptionPane.OK_CANCEL_OPTION,
      JOptionPane.WARNING_MESSAGE
    ) == JOptionPane.OK_OPTION

  private def confirmManagedOutputWrite(
      output: Path,
      plan: MenuExportPlan,
      buttonPlan: MenuButtonExportPlan,
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      generatedButtons: Vector[GeneratedMenuButton],
      generatedAliases: Vector[GeneratedEntryAlias]
  ): Boolean =
    val action =
      if Files.exists(output) then I18n.text("exportWrite.action.replace")
      else I18n.text("exportWrite.action.create")
    val emptyWarning =
      if plan.targets.isEmpty && buttonPlan.targets.isEmpty && resourceEdits.isEmpty && generatedButtons.isEmpty && generatedAliases.isEmpty then
        I18n.text("exportWrite.confirm.emptyRepairWarning")
      else ""
    val message = I18n.text("exportWrite.confirm.repair", action, output, emptyWarning)
    JOptionPane.showConfirmDialog(
      owner,
      message,
      I18n.text("exportWrite.title.repairManagedOutput"),
      JOptionPane.OK_CANCEL_OPTION,
      JOptionPane.WARNING_MESSAGE
    ) == JOptionPane.OK_OPTION

  private def dispatchWriteRequest(request: ExportWriteRequest): Unit =
    val writingMessage = I18n.text("exportWrite.status.writing")
    OutputWriteAdmission.shared.reserveWrite(request.output) match
      case Left(message) =>
        logger.warning(message)
        showMessages(request.title, Vector(I18n.text("exportWrite.status.blocked")), JOptionPane.WARNING_MESSAGE)
      case Right(admission) => startWriteRequest(request, admission, writingMessage)

  private def startWriteRequest(request: ExportWriteRequest, admission: AutoCloseable, writingMessage: String): Unit =
    writeWorker.start(
      writingMessage,
      build = () =>
        val options = request.sources.writeOptions(request.output)
        val resolvedGeneratedAliases = request.sources.resolveGeneratedAliases(request.generatedAliases)
        MenuExportWriter.write(
          request.plan,
          request.output,
          options,
          ManagedDisplayResourceEdits.toPlan(request.resourceEdits, options.reservedTgis),
          request.buttonPlan,
          request.generatedButtons,
          resolvedGeneratedAliases
        ).map(result => ExportWritePersistence.complete(result, request.afterWrite, logger)),
      onCompleted = {
        case Right(ExportWriteCompletion(result, warnings)) => logger.info(exportWriteLogSummary(result, warnings))
        case Left(failure) => logger.warning(s"DBPF export blocked: $failure")
      },
      onResult = (outcome, operation, mayPresent) =>
        outcome match
          case Right(completion @ ExportWriteCompletion(result, warnings)) =>
            val message = I18n.text(
              "exportWrite.result.wrote",
              result.output,
              result.cohortCount,
              result.targetCount,
              result.assignmentCount,
              result.resourceCount,
              result.generatedButtonCount,
              result.generatedAliasCount,
              warningText(warnings)
            )
            writeBusy.finish(operation, I18n.text("exportWrite.status.wroteFile", result.output.getFileName))
            val messageType =
              if warnings.isEmpty then JOptionPane.INFORMATION_MESSAGE
              else JOptionPane.WARNING_MESSAGE
            if mayPresent() then
              ExportWriteSuccessFlow.startRefreshBeforeDialog(
                completion,
                startRefresh = onWritten,
                showDialog = () => showTextDialog(request.title, message, messageType, tooltip = Some(ExportWriteResultDetailsText.tooltip())),
                onRefreshStartFailed = error => logger.log(Level.WARNING, "Post-export refresh could not be started", error),
                isCurrent = mayPresent
              )
          case Left(failure) =>
            writeBusy.finish(operation, I18n.text("exportWrite.status.blocked"))
            if mayPresent() then showWriteFailure(request.title, failure, JOptionPane.ERROR_MESSAGE, request.repairAction, mayPresent, deferRepair = true),
      onFailure = (error, operation, mayPresent) =>
        error match
          case _: InterruptedException => writeBusy.finish(operation, I18n.text("exportWrite.status.interrupted"))
          case _ =>
            writeBusy.finish(operation, I18n.text("exportWrite.status.failed"))
            if mayPresent() then showMessages(request.title, Vector(Option(error.getMessage).getOrElse(error.getClass.getSimpleName)), JOptionPane.ERROR_MESSAGE),
      physicalAdmission = Some(admission)
    )

  private def exportWriteLogSummary(result: MenuExportWriteResult, warnings: Vector[String]): String =
    "DBPF export completed; " +
      s"output=${result.output} " +
      s"cohorts=${result.cohortCount} " +
      s"targets=${result.targetCount} " +
      s"assignments=${result.assignmentCount} " +
      s"displayResources=${result.resourceCount} " +
      s"generatedButtons=${result.generatedButtonCount} " +
      s"generatedAliases=${result.generatedAliasCount} " +
      s"warnings=${warnings.size}"

  private def validationOptions(sources: ExportWriteSources): MenuExportWriteOptions =
    MenuExportWriteOptions(floraCycleIndex = sources.floraCycleIndex, scope = MenuExportWriteScope.ManagedOutput)

  private def showMessages(title: String, messages: Vector[String], messageType: Int): Unit =
    showTextDialog(title, messages.mkString(System.lineSeparator), messageType)

  private def showWriteFailure(
      title: String,
      failure: MenuExportWriteFailure,
      messageType: Int,
      repairAction: MenuExportWriteFailure => Option[ExportWriteFailureAction] = _ => None,
      isCurrent: () => Boolean = () => true,
      deferRepair: Boolean = false
  ): Unit =
    val action = repairAction(failure).map { repair =>
      repair.copy(run = () =>
        if isOpen() && isCurrent() then
          if deferRepair then writeWorker.continueAfterCompletion(repair.run)
          else
            writeWorker.releaseForRepair()
            repair.run()
      )
    }
    val message = ExportWriteFailureDetailsText.render(failure, entryLabel, parentLabel, repairAvailable = action.nonEmpty)
    if isOpen() && isCurrent() then
      writeInteractions.showValidationFailure(title, message, messageType, action)

  private def showTextDialog(
      title: String,
      message: String,
      messageType: Int,
      repairAction: Option[ExportWriteFailureAction] = None,
      tooltip: Option[String] = None
  ): Unit =
    val details = RichDetailsPane()
    details.setOpaque(false)
    details.setPlainText(message)
    details.setPreferredSize(dialogMessageSize(message))
    tooltip.foreach { value =>
      details.setToolTipText(value)
      details.getAccessibleContext.setAccessibleDescription(HtmlTooltips.plainText(value))
    }
    val scroll = AutoHideScrollPane(details)
    scroll.setBorder(BorderFactory.createEmptyBorder())
    scroll.setViewportBorder(BorderFactory.createEmptyBorder())
    scroll.setOpaque(false)
    scroll.getViewport.setOpaque(false)
    tooltip.foreach(scroll.setToolTipText)
    repairAction match
      case None =>
        JOptionPane.showMessageDialog(owner, scroll, title, messageType)
      case Some(action) =>
        val manualOption = I18n.text("exportWrite.failure.action.reviewManually")
        val options =
          if UiDialogSupport.isMacOs then Array[AnyRef](manualOption, action.label)
          else Array[AnyRef](action.label, manualOption)
        val answer = JOptionPane.showOptionDialog(
          owner,
          scroll,
          title,
          JOptionPane.DEFAULT_OPTION,
          messageType,
          null,
          options,
          manualOption
        )
        if answer >= 0 && answer < options.length && options(answer) == action.label then
          action.run()

  private def dialogMessageSize(message: String): Dimension =
    val normalized = message.replace("\r\n", "\n").replace('\r', '\n')
    val lines = normalized.split("\n", -1).toVector
    val widest = lines.map(_.length).maxOption.getOrElse(48)
    val width = math.min(760, math.max(500, widest * 7 + 48))
    val height = math.min(360, math.max(160, lines.size * 24 + 56))
    Dimension(width, height)

  private def warningText(warnings: Vector[String]): String =
    if warnings.isEmpty then ""
    else
      warnings.mkString(
        System.lineSeparator() + System.lineSeparator() + I18n.text("exportWrite.result.warningsHeader") + System.lineSeparator(),
        System.lineSeparator(),
        ""
      )

final case class ExportWriteCompletion(
    result: MenuExportWriteResult,
    warnings: Vector[String]
)

private[ui] final case class ExportWriteInteractions(
    chooseOutputFile: () => Option[NativeFileChooser.SaveSelection],
    confirmOverwrite: (Path, MenuExportPlan, MenuButtonExportPlan, Vector[ManagedDisplayResourceEdit], Vector[GeneratedMenuButton], Vector[GeneratedEntryAlias]) => Boolean,
    confirmManagedOutputWrite: (Path, MenuExportPlan, MenuButtonExportPlan, Vector[ManagedDisplayResourceEdit], Vector[GeneratedMenuButton], Vector[GeneratedEntryAlias]) => Boolean,
    showValidationFailure: (String, String, Int, Option[ExportWriteFailureAction]) => Unit = (_, _, _, _) => ()
)

private[ui] final case class ExportWriteRequest(
    plan: MenuExportPlan,
    buttonPlan: MenuButtonExportPlan,
    resourceEdits: Vector[ManagedDisplayResourceEdit],
    generatedButtons: Vector[GeneratedMenuButton],
    generatedAliases: Vector[GeneratedEntryAlias],
    output: Path,
    afterWrite: Path => Vector[String],
    title: String,
    repairAction: MenuExportWriteFailure => Option[ExportWriteFailureAction],
    sources: ExportWriteSources
)

object ExportWriteSuccessFlow:
  def startRefreshBeforeDialog(
      completion: ExportWriteCompletion,
      startRefresh: ExportWriteCompletion => Unit,
      showDialog: () => Unit,
      onRefreshStartFailed: Throwable => Unit = _ => (),
      isCurrent: () => Boolean = () => true
  ): Unit =
    if !isCurrent() then return
    try startRefresh(completion)
    catch case NonFatal(error) => onRefreshStartFailed(error)
    if isCurrent() then showDialog()
