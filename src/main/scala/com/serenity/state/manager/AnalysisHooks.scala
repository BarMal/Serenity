package com.serenity.state.manager

import cats.effect.IO

/** Seams on the analysis lane, so a spec or benchmark can hold the spell check at a known point: `beforeJob` runs ahead
  * of each document analysis, `beforeSlice` ahead of each slice of a whole-document read.
  */
final case class AnalysisHooks(beforeJob: IO[Unit] = IO.unit, beforeSlice: IO[Unit] = IO.unit)

object AnalysisHooks:
  val none: AnalysisHooks = AnalysisHooks()
