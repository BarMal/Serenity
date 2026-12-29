package com.serenity.session

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

/** Where a document's versions are kept (#1208). The one place that decides it, so where they live can change (the
  * owner is still choosing between the app's own folder and one beside the manuscript) without touching the store.
  */
trait HistoryLocation:

  /** The folder holding `document`'s versions. */
  def folderOf(document: Path): Path

  /** Every document folder the size cap counts. */
  def documentFolders: List[Path]

object HistoryLocation:

  /** Under one root, such as `~/.serenity/history`, one folder per document named by the digest of its real path. */
  def under(root: Path): HistoryLocation =
    new HistoryLocation:
      def folderOf(document: Path): Path =
        val absolute = document.toAbsolutePath.normalize
        val resolved = if Files.exists(absolute) then absolute.toRealPath() else absolute
        root.resolve(RevisionHistory.sha256(resolved.toString.getBytes(StandardCharsets.UTF_8)))

      def documentFolders: List[Path] =
        if !Files.isDirectory(root) then Nil
        else
          val listing = Files.list(root)
          try listing.iterator().asScala.filter(Files.isDirectory(_)).toList
          finally listing.close()
