package com.serenity.config

import java.nio.file.Files

import cats.effect.IO
import cats.effect.unsafe.implicits.global

/** Run by [[ConfigColourAwtFreeSpec]] in a separate JVM whose class loading the spec reads. Loads a config file that
  * sets the status-line colours through the path `Main` loads the user's file with, writes the result back out and
  * loads that again, then reports on stdout what it read and whether the colours survived.
  */
object ConfigColourAwtFreeChild:

  private val Source =
    """status.foreground_color = "#11223344"
      |status.background_color = "#A0B0C0"
      |""".stripMargin

  private def loaded(text: String): IO[AppConfig] =
    IO.blocking(Files.createTempFile("serenity-colour", ".conf"))
      .bracket(path => IO.blocking(Files.writeString(path, text)) >> ConfigManager.loadConfigIO(Some(path.toString)))(
        path => IO.blocking(Files.deleteIfExists(path): Unit)
      )

  def main(args: Array[String]): Unit =
    val (first, second) =
      loaded(Source)
        .flatMap(config => loaded(ConfigManager.configToString(config)).map(again => (config, again)))
        .map((config, again) => (config.statusLine.colors, again.statusLine.colors))
        .unsafeRunSync()
    val hex = (first.foreground.toList ++ first.background.toList).map(ConfigFieldSyntax.colorToHex)
    System.out.println(s"colours ${hex.mkString(" ")}")
    System.out.println(s"round trip ${if first == second then "kept" else "changed"}")
    System.exit(0)
