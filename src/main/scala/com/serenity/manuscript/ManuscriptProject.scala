package com.serenity.manuscript

import java.nio.file.Path

/** A book the editor treats as one project (#3225): the sources a `manuscript.conf` includes, in its order, resolved
  * beside it -- the same files export compiles -- and the word goals it sets for the whole book and for a day.
  */
final case class ManuscriptProject(
    dir: Path,
    sources: List[Path],
    goal: Option[Int] = None,
    dailyGoal: Option[Int] = None
)

object ManuscriptProject:

  def confIn(dir: Path): Path = dir.resolve(ManuscriptConf.FileName)

  /** The project `confText` describes, or `None` when it includes no source. */
  def fromConf(dir: Path, confText: String): Either[CompileError, Option[ManuscriptProject]] =
    for
      spec  <- ManuscriptConf.decode(confText, CompileSpec.forTitle(""))
      goals <- ManuscriptConf.goals(confText)
    yield spec.includedSourcePaths.map(dir.resolve(_).normalize) match
      case Nil     => None
      case sources => Some(ManuscriptProject(dir, sources, goals.book, goals.daily))
