package com.serenity.session

import java.nio.file.{Files, Path, Paths}

import scala.util.Try

/** Where a session root keeps its files, and which session file names stay inside it. */
private[session] object SessionPaths:

  val IndexFileName         = "session-index.json"
  val PendingFileName       = "session-write.pending.json"
  val SessionsDirectoryName = "sessions"

  // The per-segment symlink walk below is O(path depth); left as-is rather than short-circuited for shallow
  // paths because session file names are one segment in practice (`canonicalSessionFileName` only ever emits
  // "<uuid>.json" or the fixed default name) -- so the loop already costs a single `Files.isSymbolicLink` call
  // per save/read, and there is no deep-path case in real use worth special-casing at the risk of weakening the
  // traversal defense for a hand-crafted `sessionFileName`.
  /** `sessionFileName` inside `sessionsRoot`, or `None` for a name that would reach outside it or through a link. */
  def safeSessionPath(sessionsRoot: Path, sessionFileName: String): Option[Path] =
    val portableName = sessionFileName.replace('\\', '/')
    Try {
      val path                = Paths.get(portableName)
      val resolved            = sessionsRoot.resolve(portableName).normalize
      val windowsAbsolute     = portableName.matches("^[A-Za-z]:/.*") || portableName.startsWith("//")
      val sessionsRootSymlink = Files.isSymbolicLink(sessionsRoot)
      val relative            = sessionsRoot.relativize(resolved)
      val hasSymlink = (0 until relative.getNameCount).exists { index =>
        Files.isSymbolicLink(sessionsRoot.resolve(relative.subpath(0, index + 1)))
      }
      if !sessionsRootSymlink && !windowsAbsolute && !path.isAbsolute && resolved.startsWith(
            sessionsRoot
          ) && resolved != sessionsRoot && !hasSymlink
      then Some(resolved)
      else None
    }.toOption.flatten
