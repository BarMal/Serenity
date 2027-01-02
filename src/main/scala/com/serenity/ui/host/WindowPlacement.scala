package com.serenity.ui.host

import java.nio.file.{Files, Path, Paths}

import scala.util.Try

import cats.effect.IO
import com.serenity.config.PreferredWindowSize
import com.serenity.io.AtomicFileWriter
import io.circe.generic.semiauto.deriveCodec
import io.circe.parser.decode
import io.circe.syntax.*
import io.circe.{Codec, Json}

/** Where a window was and how large, in the window system's coordinates, with the bounds it restores to when it is
  * maximized (#3231). On native Wayland a client can neither read nor set its place, so only the size and the maximized
  * state come back there; a compositor may also place a window itself, whatever is asked.
  */
final case class WindowPlacement(x: Int, y: Int, width: Int, height: Int, maximized: Boolean)

/** A part of a screen a window may use, in the same coordinates as [[WindowPlacement]]. */
final case class ScreenArea(x: Int, y: Int, width: Int, height: Int)

object WindowPlacement:

  /** How much of a saved window must still be on one screen for it to reopen there: enough to take hold of. */
  val MinVisibleWidth: Int  = 160
  val MinVisibleHeight: Int = 48

  /** `saved` where it was if a screen still shows enough of it; otherwise centred on the first screen at its size,
    * shrunk to fit. None when there is no screen at all.
    */
  def onScreens(saved: WindowPlacement, screens: List[ScreenArea]): Option[WindowPlacement] =
    screens.headOption.map { first =>
      val sized = saved.copy(
        width = saved.width.max(PreferredWindowSize.MinWidth),
        height = saved.height.max(PreferredWindowSize.MinHeight)
      )
      if screens.exists(showsEnoughOf(sized, _)) then sized else centredOn(first, sized)
    }

  private def showsEnoughOf(placement: WindowPlacement, screen: ScreenArea): Boolean =
    val across = (placement.x + placement.width).min(screen.x + screen.width) - placement.x.max(screen.x)
    val down   = (placement.y + placement.height).min(screen.y + screen.height) - placement.y.max(screen.y)
    across >= MinVisibleWidth && down >= MinVisibleHeight

  private def centredOn(screen: ScreenArea, placement: WindowPlacement): WindowPlacement =
    val width  = placement.width.min(screen.width)
    val height = placement.height.min(screen.height)
    placement.copy(
      x = screen.x + (screen.width - width) / 2,
      y = screen.y + (screen.height - height) / 2,
      width = width,
      height = height
    )

/** `~/.serenity/window.json`: machine state beside the font catalogue, not user config. A file that cannot be read is
  * no placement, and the window opens as it did before there was one.
  */
final case class WindowPlacementStore(path: Path):
  import WindowPlacementStore.{Stored, Version}

  def readBlocking(): Option[WindowPlacement] =
    Try(Files.readString(path)).toOption
      .flatMap(decode[Stored](_).toOption)
      .filter(_.version == Version)
      .map(stored => WindowPlacement(stored.x, stored.y, stored.width, stored.height, stored.maximized))

  def write(placement: WindowPlacement): IO[Unit] =
    val stored = Stored(Version, placement.x, placement.y, placement.width, placement.height, placement.maximized)
    IO.blocking(Option(path.getParent).foreach(Files.createDirectories(_))) >>
      AtomicFileWriter.writeString(path, (stored.asJson: Json).noSpaces)

object WindowPlacementStore:

  private val Version = 1

  def defaultPath: Path = Paths.get(System.getProperty("user.home"), ".serenity", "window.json")

  def default: WindowPlacementStore = WindowPlacementStore(defaultPath)

  final private case class Stored(version: Int, x: Int, y: Int, width: Int, height: Int, maximized: Boolean)

  private given Codec[Stored] = deriveCodec
