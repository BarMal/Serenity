package com.serenity.ui.theme.appearance

import java.util.Locale

import cats.effect.IO
import cats.syntax.all.*

/** Reads each OS's own answer to "should less move?"; `None` where a command gave none. */
object OsMotionParsers:

  private val PreferencesMask   = """UserPreferencesMask\s+REG_BINARY\s+([0-9a-fA-F]+)""".r.unanchored
  private val PortalValue       = """uint32 (\d+)""".r.unanchored
  private val PortalReduced     = "1"
  private val AnimationsByte    = 4
  private val ClientAnimationOn = 0x02

  /** The key does not exist until the setting is first used. */
  def macOs(reduceMotion: Option[ProcessOutput]): Option[Boolean] =
    reduceMotion.map(output => output.succeeded && output.text == "1")

  /** "Animation effects" is one bit of a mask, set while they are on: what `SPI_GETCLIENTAREAANIMATION` reads. */
  def windows(preferencesMask: Option[ProcessOutput]): Option[Boolean] =
    answered(preferencesMask)
      .collect { case PreferencesMask(hex) => hex.grouped(2).toList }
      .flatMap(
        _.lift(AnimationsByte).map(byte => (Integer.parseInt(byte, 16) & ClientAnimationOn) == 0)
      )

  def portal(reducedMotion: Option[ProcessOutput]): Option[Boolean] =
    answered(reducedMotion).collect { case PortalValue(value) => value == PortalReduced }

  def gnome(enableAnimations: Option[ProcessOutput]): Option[Boolean] =
    answered(enableAnimations).flatMap(_.toBooleanOption).map(enabled => !enabled)

  /** KDE has only a speed for its animations, which is 0 when they are instant. */
  def kde(durationFactor: Option[ProcessOutput]): Option[Boolean] =
    answered(durationFactor).flatMap(_.toDoubleOption).map(_ == 0.0)

  private def answered(output: Option[ProcessOutput]): Option[String] = output.filter(_.succeeded).map(_.text)

trait OsMotionDetector:
  /** Whether the OS asks for less motion. Never fails: an OS that does not say is taken not to ask. */
  def reduces: IO[Boolean]

object OsMotionDetector:

  lazy val system: OsMotionDetector = forOs(System.getProperty("os.name", ""), ProcessRunner.system)

  def forOs(osName: String, run: ProcessRunner): OsMotionDetector =
    val name = osName.toLowerCase(Locale.ROOT)
    val questions: List[IO[Option[Boolean]]] =
      if name.contains("mac") then List(run(MacOsReduceMotion).map(OsMotionParsers.macOs))
      else if name.contains("win") then List(run(WindowsPreferencesMask).map(OsMotionParsers.windows))
      else if name.contains("linux") || name.contains("bsd") || name.contains("nix") then
        List(
          run(PortalReducedMotion).map(OsMotionParsers.portal),
          run(GnomeEnableAnimations).map(OsMotionParsers.gnome),
          run(KdeAnimationDuration).map(OsMotionParsers.kde)
        )
      else Nil
    new OsMotionDetector:
      def reduces: IO[Boolean] = questions.existsM(_.map(_.contains(true)).handleError(_ => false))

  private val MacOsReduceMotion = List("defaults", "read", "com.apple.universalaccess", "reduceMotion")

  private val WindowsPreferencesMask =
    List("reg", "query", "HKCU\\Control Panel\\Desktop", "/v", "UserPreferencesMask")

  private val PortalReducedMotion = List(
    "gdbus",
    "call",
    "--session",
    "--dest",
    "org.freedesktop.portal.Desktop",
    "--object-path",
    "/org/freedesktop/portal/desktop",
    "--method",
    "org.freedesktop.portal.Settings.ReadOne",
    "org.freedesktop.appearance",
    "reduced-motion"
  )

  private val GnomeEnableAnimations = List("gsettings", "get", "org.gnome.desktop.interface", "enable-animations")

  private val KdeAnimationDuration =
    List("kreadconfig6", "--file", "kdeglobals", "--group", "KDE", "--key", "AnimationDurationFactor")
