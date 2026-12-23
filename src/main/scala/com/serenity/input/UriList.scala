package com.serenity.input

import java.net.URI
import java.nio.file.{Path, Paths}

import cats.syntax.either.*

/** RFC 2483 `text/uri-list`: one URI a line, `#` starts a comment. Only `file:` URIs name something the editor can
  * open.
  */
object UriList:

  def paths(uriList: String): List[Path] =
    uriList.linesIterator.map(_.trim).filterNot(line => line.isEmpty || line.startsWith("#")).flatMap(pathOf).toList

  private def pathOf(line: String): Option[Path] =
    Either
      .catchNonFatal(new URI(line))
      .toOption
      .filter(uri => "file".equalsIgnoreCase(uri.getScheme))
      .flatMap(uri => Either.catchNonFatal(Paths.get(uri)).toOption)
