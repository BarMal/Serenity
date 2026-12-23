package com.serenity.session

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.concurrent.duration.FiniteDuration

import cats.effect.IO
import com.serenity.io.FileStamp

final class SessionDecodes private (
    clock: IO[FiniteDuration],
    attributes: FileStamp.Attributes,
    read: Path => IO[String]
):

  def decoded(path: Path): IO[SessionState] =
    read(path).flatMap(json => IO.fromEither(_root_.io.circe.parser.decode[SessionState](json)))

  def prefetchCurrent(sessionRoot: Path): IO[Unit] =
    val _ = (clock, attributes, sessionRoot)
    IO.unit

object SessionDecodes:

  private val readUtf8: Path => IO[String] =
    path => IO.blocking(new String(Files.readAllBytes(path), StandardCharsets.UTF_8))

  def apply(
    clock: IO[FiniteDuration] = IO.realTime,
    attributes: FileStamp.Attributes = FileStamp.filesystem,
    read: Path => IO[String] = readUtf8
  ): SessionDecodes =
    new SessionDecodes(clock, attributes, read)
