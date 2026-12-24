package com.serenity.ui.fonts

import java.nio.charset.StandardCharsets
import java.util.concurrent.{CompletableFuture, TimeUnit}

import scala.util.Try

import cats.effect.IO

/** The physical family each of AWT's logical font names stands for on Linux, so the font layout measures with and the
  * font a surface draws with are the same face. AWT's logical fonts are composites it resolves in its own way, and a
  * surface that is not AWT cannot ask which face that is; naming one family for both makes measured equal drawn.
  *
  * Only Linux resolves, and only the five logical names. Elsewhere a logical name stays itself, because there the
  * composite is not its first physical family: measured on a Windows runner, `SansSerif` and `Arial` advance alike but
  * the composite's ascent is 12.06 against Arial's 10.86 (a 16-pixel line against 14), so handing AWT the physical
  * family would change every line height. Any other family, the bundled ones included, passes through, and so does a
  * logical name when fontconfig names no installed family for it.
  */
final class LogicalFontFamilies(
    osName: String,
    installedFamilies: Set[String],
    fontconfigBest: String => Option[String]
):

  // Fontconfig is asked once for each generic family, when the resolver is made: on Linux only, and never again.
  private val fontconfigFamilies: Map[String, Option[String]] =
    if LogicalFontFamilies.isLinux(osName) then
      LogicalFontFamilies.Generic.values.toSet.map(generic => generic -> fontconfigBest(generic)).toMap
    else Map.empty

  def resolve(family: String): String =
    LogicalFontFamilies
      .genericOf(family)
      .flatMap(generic =>
        fontconfigFamilies.get(generic).flatten.filter(name => installedFamilies.contains(name.toLowerCase))
      )
      .getOrElse(family)

object LogicalFontFamilies:

  private[fonts] val Generic = Map(
    "serif"       -> "serif",
    "sansserif"   -> "sans-serif",
    "dialog"      -> "sans-serif",
    "monospaced"  -> "monospace",
    "dialoginput" -> "monospace"
  )

  private val Windows = Map(
    "serif"       -> "Times New Roman",
    "sansserif"   -> "Arial",
    "dialog"      -> "Arial",
    "monospaced"  -> "Courier New",
    "dialoginput" -> "Courier New"
  )

  private val MacOs = Map(
    "serif"       -> "Times",
    "sansserif"   -> "Helvetica",
    "dialog"      -> "Helvetica",
    "monospaced"  -> "Courier",
    "dialoginput" -> "Courier"
  )

  private[fonts] def genericOf(family: String): Option[String] = Generic.get(family.toLowerCase)

  private[fonts] def isLinux(osName: String): Boolean = !osName.toLowerCase.contains("windows") && !isMac(osName)

  private def isMac(osName: String): Boolean = osName.toLowerCase.contains("mac")

  /** The family the JDK documents AWT's logical `logical` font as drawn in on Windows and macOS ("Physical and Logical
    * Fonts"); Linux has none, as there fontconfig decides. It is for the Skia side only, which must draw some face for
    * a logical name; AWT keeps the logical font there.
    */
  def documentedFamily(logical: String, osName: String): Option[String] =
    val key = logical.toLowerCase
    if osName.toLowerCase.contains("windows") then Windows.get(key)
    else if isMac(osName) then MacOs.get(key)
    else None

  /** This machine's resolver: the OS is asked once per generic family, and only about the five logical names. On Linux
    * the installed families are fontconfig's, the list Skia draws from; nothing is asked elsewhere, where nothing
    * resolves.
    */
  lazy val system: LogicalFontFamilies =
    val osName = System.getProperty("os.name", "")
    new LogicalFontFamilies(
      osName,
      if isLinux(osName) then Fontconfig.installedFamilies().map(_.toLowerCase) else Set.empty,
      Fontconfig.bestFamily
    )

  /** Makes `resolver` ahead of its first use, which then finds it made or waits for it. A failure is left for that use
    * to meet as it would have: a lazy value that fails to make stays unmade, and is made again when next asked for.
    */
  def warmUp(resolver: => LogicalFontFamilies = system): IO[Unit] =
    IO.blocking(resolver).void.handleError(_ => ())

  /** This machine's families that can draw Latin text, where fontconfig decides the fonts. */
  private[fonts] def listedByFontconfig: Option[List[Fontconfig.Listed]] =
    if isLinux(System.getProperty("os.name", "")) then Fontconfig.latinFamilies() else None

  val Serif: String       = "Serif"
  val SansSerif: String   = "SansSerif"
  val Monospaced: String  = "Monospaced"
  val Dialog: String      = "Dialog"
  val DialogInput: String = "DialogInput"

  val Logical: Set[String] = Set(Serif, SansSerif, Monospaced, Dialog, DialogInput)

/** What `fc-match` ranks first for a generic family. A missing tool, a failure or a slow answer is no answer. */
object Fontconfig:

  private val TimeoutSeconds = 2L

  def parseFamily(output: String): Option[String] =
    output.linesIterator.map(_.trim).find(_.nonEmpty).map(_.takeWhile(_ != ',').trim).filter(_.nonEmpty)

  /** `fc-list` prints one font a line, each family it goes by separated by commas. */
  def parseFamilies(output: String): Set[String] =
    output.linesIterator.flatMap(_.split(',')).map(_.trim).filter(_.nonEmpty).toSet

  def bestFamily(generic: String): Option[String] =
    run("fc-match", "-f", "%{family[0]}", generic).flatMap(parseFamily)

  /** Every name an installed family goes by, as `fc-list` reports it. */
  def installedFamilies(): Set[String] =
    run("fc-list", ":", "family").fold(Set.empty)(parseFamilies)

  /** An installed family, and whether its glyphs all have one width. */
  final case class Listed(family: String, fixedPitch: Boolean)

  // `FC_MONO`; `FC_CHARCELL`, 110, is fixed too, while `FC_DUAL`, 90, has two widths.
  private val FixedSpacing = 100

  /** Each installed family that covers English, under its first name. */
  def latinFamilies(): Option[List[Listed]] =
    run("fc-list", "-f", "%{family[0]}\t%{spacing}\n", ":lang=en").map(parseListed)

  /** A line a font: its family, a tab, and its spacing when it states one. A family with any fixed-pitch font is one.
    */
  def parseListed(output: String): List[Listed] =
    output.linesIterator
      .map(_.split('\t').map(_.trim))
      .collect {
        case fields if fields.headOption.exists(_.nonEmpty) =>
          Listed(fields(0), fields.lift(1).flatMap(_.toIntOption).exists(_ >= FixedSpacing))
      }
      .toList
      .groupMapReduce(_.family)(_.fixedPitch)(_ || _)
      .map(Listed(_, _))
      .toList
      .sortBy(_.family)

  /** The output is read while the tool runs, so a long list cannot fill the pipe and stall it past the timeout. */
  private def run(command: String*): Option[String] =
    Try {
      val process = new ProcessBuilder(command*).redirectError(ProcessBuilder.Redirect.DISCARD).start()
      process.getOutputStream.close()
      val output =
        CompletableFuture.supplyAsync(() => new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8))
      if process.waitFor(TimeoutSeconds, TimeUnit.SECONDS) && process.exitValue() == 0 then
        Some(output.get(TimeoutSeconds, TimeUnit.SECONDS))
      else
        process.destroyForcibly()
        None
    }.toOption.flatten
