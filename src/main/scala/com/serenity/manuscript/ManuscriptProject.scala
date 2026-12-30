package com.serenity.manuscript

import java.nio.file.Path

/** A book the editor treats as one project (#3225): the sources a `manuscript.conf` includes, in its order, resolved
  * beside it -- the same files export compiles.
  */
final case class ManuscriptProject(dir: Path, sources: List[Path])

object ManuscriptProject:

  def confIn(dir: Path): Path = dir.resolve(ManuscriptConf.FileName)

  /** The project `confText` describes, or `None` when it includes no source. */
  def fromConf(dir: Path, confText: String): Either[CompileError, Option[ManuscriptProject]] =
    ManuscriptConf
      .decode(confText, CompileSpec.forTitle(""))
      .map(_.includedSourcePaths.map(dir.resolve(_).normalize))
      .map {
        case Nil     => None
        case sources => Some(ManuscriptProject(dir, sources))
      }
