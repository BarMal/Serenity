package com.serenity.input

import java.nio.charset.StandardCharsets

import cats.effect.IO

/** A [[SystemClipboard]] backed by an external CLI tool (`wl-copy`/`wl-paste`, `xclip`, `xsel`). */
object ExternalToolClipboard:

  final case class ProcessOutput(exitCode: Int, stdout: String)

  /** Runs one clipboard command to completion, feeding `stdin` (if any). Abstracted from the real process so specs can
    * stub it instead of shelling out.
    */
  private[input] trait ProcessRunner:
    def run(command: List[String], stdin: Option[String]): IO[ProcessOutput]

  private object SystemProcessRunner extends ProcessRunner:

    override def run(command: List[String], stdin: Option[String]): IO[ProcessOutput] =
      IO.blocking {
        val builder = new ProcessBuilder(command*)
        builder.redirectErrorStream(false)
        val process = builder.start()
        stdin.foreach { text =>
          process.getOutputStream.write(text.getBytes(StandardCharsets.UTF_8))
          process.getOutputStream.close()
        }
        val output = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
        ProcessOutput(process.waitFor(), output)
      }

  def apply(tool: ExternalClipboardTool): SystemClipboard[IO] = apply(tool, SystemProcessRunner)

  private[input] def apply(tool: ExternalClipboardTool, runner: ProcessRunner): SystemClipboard[IO] =
    SystemClipboard(
      readText = run(runner, tool.readCommand, None).map(_.map(Option(_))),
      writeText = text => run(runner, tool.writeCommand, Some(text)).map(_.map(_ => ()))
    )

  private def run(
    runner: ProcessRunner,
    command: List[String],
    stdin: Option[String]
  ): IO[Either[ClipboardFailure, String]] =
    val name = command.headOption.getOrElse("clipboard tool")
    runner
      .run(command, stdin)
      .map { output =>
        if output.exitCode == 0 then Right(output.stdout)
        else Left(ClipboardFailure.ToolFailed(name, s"exited with status ${output.exitCode}"))
      }
      .handleError(error =>
        Left(ClipboardFailure.ToolFailed(name, Option(error.getMessage).getOrElse(error.getClass.getSimpleName)))
      )
