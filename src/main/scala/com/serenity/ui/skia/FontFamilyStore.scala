package com.serenity.ui.skia

import java.nio.file.{Files, Path, Paths}

import scala.util.Try

import cats.effect.IO
import com.serenity.io.AtomicFileWriter
import com.serenity.ui.skia.FontFamilyRecord.Offered
import io.circe.generic.semiauto.deriveCodec
import io.circe.parser.decode
import io.circe.syntax.*
import io.circe.{Codec, Json}

/** `~/.serenity/font-families.json`: only a saving of time, so it can be deleted, and one that cannot be read is an
  * empty one.
  */
final class FontFamilyStore(path: Path):
  import FontFamilyStore.{Stored, Version}

  def readBlocking(): FontFamilyRecord =
    Try(Files.readString(path)).toOption
      .flatMap(decode[Stored](_).toOption)
      .filter(_.version == Version)
      .fold(FontFamilyRecord.empty)(stored => FontFamilyRecord(stored.families))

  def write(record: FontFamilyRecord): IO[Unit] =
    IO.blocking(Option(path.getParent).foreach(Files.createDirectories(_))) >>
      AtomicFileWriter.writeString(path, (Stored(Version, record.families).asJson: Json).noSpaces)

object FontFamilyStore:

  /** Raise it whenever [[SkiaInstalledFonts.classify]] would answer differently for the same font. */
  private val Version = 1

  def defaultPath: Path = Paths.get(System.getProperty("user.home"), ".serenity", "font-families.json")

  final private case class Stored(version: Int, families: Map[String, Option[Offered]])

  private given Codec[Offered] = deriveCodec
  private given Codec[Stored]  = deriveCodec
