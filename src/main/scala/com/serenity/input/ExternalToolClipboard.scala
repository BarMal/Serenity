package com.serenity.input

import scala.concurrent.duration.*

import cats.effect.IO
import com.serenity.process.{OutputHandling, ProcessOwner, ProcessService, ProcessSpec}

/** A [[SystemClipboard]] backed by an external CLI tool (`wl-copy`/`wl-paste`, `xclip`, `xsel`, `pbcopy`/`pbpaste`). */
object ExternalToolClipboard:

  final case class ProcessOutput(exitCode: Int, stdout: String)

  /** Runs one clipboard command to completion, feeding `stdin` (if any). Abstracted from the process service so specs
    * can stub it instead of shelling out.
    */
  private[input] trait ProcessRunner:
    def run(command: List[String], environment: Map[String, String], stdin: Option[String]): IO[ProcessOutput]

  private val Timeout = 5.seconds

  /** A write's output is discarded: the tool may leave a child serving the clipboard with that output still open. */
  private[input] def runnerOver(service: ProcessService): ProcessRunner =
    (command, environment, stdin) =>
      val output = if stdin.isDefined then OutputHandling.Discard else OutputHandling.Capture
      service
        .run(
          ProcessSpec(command, ProcessOwner("clipboard"), environment = environment, stdin = stdin, output = output),
          Timeout
        )
        .flatMap {
          case Some(result) => IO.pure(ProcessOutput(result.exitCode, result.output))
          case None =>
            IO.raiseError(
              new IllegalStateException(s"could not be started, or did not finish within ${Timeout.toSeconds} s")
            )
        }

  def apply(tool: ExternalClipboardTool, service: ProcessService): SystemClipboard[IO] =
    apply(tool, runnerOver(service))

  private[input] def apply(tool: ExternalClipboardTool, runner: ProcessRunner): SystemClipboard[IO] =
    over(tool, ClipboardCommands(tool.writeCommand, tool.readCommand), runner)

  /** The tool's primary selection, for a tool that has one. */
  def primary(tool: ExternalClipboardTool, service: ProcessService): Option[SystemClipboard[IO]] =
    primary(tool, runnerOver(service))

  private[input] def primary(tool: ExternalClipboardTool, runner: ProcessRunner): Option[SystemClipboard[IO]] =
    tool.primaryCommands.map(over(tool, _, runner))

  private def over(
    tool: ExternalClipboardTool,
    commands: ClipboardCommands,
    runner: ProcessRunner
  ): SystemClipboard[IO] =
    SystemClipboard(
      readText = run(runner, tool, commands.read, None).map(_.map(Option(_))),
      writeText = text => run(runner, tool, commands.write, Some(text)).map(_.map(_ => ()))
    )

  private def run(
    runner: ProcessRunner,
    tool: ExternalClipboardTool,
    command: List[String],
    stdin: Option[String]
  ): IO[Either[ClipboardFailure, String]] =
    val name = command.headOption.getOrElse("clipboard tool")
    runner
      .run(command, tool.environment, stdin)
      .map { output =>
        if output.exitCode == 0 then Right(output.stdout)
        else Left(ClipboardFailure.ToolFailed(name, s"exited with status ${output.exitCode}"))
      }
      .handleError(error =>
        Left(ClipboardFailure.ToolFailed(name, Option(error.getMessage).getOrElse(error.getClass.getSimpleName)))
      )
