package com.serenity.session

import java.nio.file.Path

import cats.effect.IO

/** Where versions of documents are kept: [[RevisionHistory]], seen by the [[VersionKeeper]] that orders the writes. */
trait VersionStore:

  def versionOnSave(document: Path, bytes: Array[Byte], digest: String, words: Option[Int] = None): IO[Unit]

  def keep(
    document: Path,
    bytes: Array[Byte],
    digest: String,
    reason: VersionReason,
    name: Option[String],
    words: Option[Int] = None
  ): IO[Option[Version]]

  def versionsWithWords(document: Path, count: Array[Byte] => IO[Option[Int]]): IO[List[Version]]

  def read(document: Path, version: Version): IO[Array[Byte]]

  /** Gives `document`, opened with no history of its own, the history it left when moved or renamed outside Serenity;
    * whether it did.
    */
  def adoptMoved(document: Path, digest: String): IO[Boolean]
