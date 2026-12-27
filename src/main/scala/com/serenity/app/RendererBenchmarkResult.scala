package com.serenity.app

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths, StandardCopyOption}
import java.time.Instant

import cats.effect.IO
import com.serenity.app.RendererChoice.{BurstStats, Candidate, CandidateRuns, Clock, Outcome, Workload}
import io.circe.syntax.*
import io.circe.{Decoder, DecodingFailure, HCursor, Json}

/** What `serenity --optimize-renderer` measured on this machine, kept beside the config so the next run can say whether
  * it still applies (#2618).
  *
  * A result is only as good as the setup it was measured on: it is read as stale as soon as any part of the [[Key]]
  * differs, and a stale result is shown, never applied. A file that cannot be read back is the same as no file.
  */
object RendererBenchmarkResult:

  /** Everything that can change which renderer is fastest. */
  final case class Key(
      glRenderer: String,
      os: String,
      toolkit: String,
      display: String,
      jvm: String,
      skiko: String,
      powerState: String
  ):

    def differencesFrom(other: Key): List[String] =
      List(
        "GL renderer" -> (glRenderer != other.glRenderer),
        "OS"          -> (os != other.os),
        "toolkit"     -> (toolkit != other.toolkit),
        "display"     -> (display != other.display),
        "JVM"         -> (jvm != other.jvm),
        "Skiko"       -> (skiko != other.skiko),
        "power state" -> (powerState != other.powerState)
      ).collect { case (name, true) => name }

  final case class Stored(key: Key, measuredAt: Instant, results: List[CandidateRuns])

  enum Standing:
    case Absent
    case Applies(stored: Stored)
    case Stale(stored: Stored, changed: List[String])

  /** 2 added the typing p95 and the scale, 3 the clock's resolution, 4 which clock a run was measured by, 5 the canvas
    * size and the scale under its true name, `jvmScale`; a file of any other version is read as absent and measured
    * again.
    */
  val SchemaVersion: Int = 5

  val fileName: String = "render-benchmark.json"

  def defaultPath: Path = Paths.get(System.getProperty("user.home"), ".serenity", fileName)

  def standing(current: Key, stored: Option[Stored]): Standing =
    stored.fold(Standing.Absent) { result =>
      result.key.differencesFrom(current) match
        case Nil     => Standing.Applies(result)
        case changed => Standing.Stale(result, changed)
    }

  private def keyJson(key: Key): Json = Json.obj(
    "glRenderer" -> key.glRenderer.asJson,
    "os"         -> key.os.asJson,
    "toolkit"    -> key.toolkit.asJson,
    "display"    -> key.display.asJson,
    "jvm"        -> key.jvm.asJson,
    "skiko"      -> key.skiko.asJson,
    "powerState" -> key.powerState.asJson
  )

  private[app] def outcomeJson(outcome: Outcome): Json = outcome match
    case Outcome.Measured(workload) =>
      Json
        .obj(
          "typingP50Ms"       -> workload.typingP50Ms.asJson,
          "typingP95Ms"       -> workload.typingP95Ms.asJson,
          "jvmScale"          -> workload.scale.asJson,
          "canvasPixels"      -> workload.canvasPixels.asJson,
          "clockResolutionMs" -> workload.clockResolutionMs.asJson,
          "clock"             -> workload.clock.label.asJson,
          "fullWindowMs"      -> workload.fullWindowMs.asJson
        )
        .deepMerge(Json.fromFields(workload.burst.map(stats => "burst" -> burstJson(stats))))
    case Outcome.Failed(reason) =>
      Json.obj("failed" -> reason.asJson)

  private def burstJson(stats: BurstStats): Json = Json.obj(
    "bursts"        -> stats.bursts.asJson,
    "keys"          -> stats.keys.asJson,
    "spacingMs"     -> stats.spacingMs.asJson,
    "lastKeyP50Ms"  -> stats.lastKeyP50Ms.asJson,
    "lastKeyP95Ms"  -> stats.lastKeyP95Ms.asJson,
    "worstKeyP50Ms" -> stats.worstKeyP50Ms.asJson,
    "drainP50Ms"    -> stats.drainP50Ms.asJson,
    "drainP95Ms"    -> stats.drainP95Ms.asJson,
    "timedOut"      -> stats.timedOut.asJson
  )

  private def resultsJson(results: List[CandidateRuns]): Json =
    Json.arr(results.map { runs =>
      Json.obj("candidate" -> runs.candidate.label.asJson, "runs" -> Json.arr(runs.runs.map(outcomeJson)*))
    }*)

  def encode(stored: Stored): String =
    Json
      .obj(
        "schema"     -> SchemaVersion.asJson,
        "key"        -> keyJson(stored.key),
        "measuredAt" -> stored.measuredAt.toString.asJson,
        "results"    -> resultsJson(stored.results)
      )
      .spaces2

  private given Decoder[Key] = (cursor: HCursor) =>
    for
      glRenderer <- cursor.get[String]("glRenderer")
      os         <- cursor.get[String]("os")
      toolkit    <- cursor.get[String]("toolkit")
      display    <- cursor.get[String]("display")
      jvm        <- cursor.get[String]("jvm")
      skiko      <- cursor.get[String]("skiko")
      powerState <- cursor.get[String]("powerState")
    yield Key(glRenderer, os, toolkit, display, jvm, skiko, powerState)

  private given Decoder[Instant] = Decoder.decodeString.emap(text =>
    Right(text).flatMap(raw => scala.util.Try(Instant.parse(raw)).toEither.left.map(_ => s"not a time: $raw"))
  )

  private given Decoder[Candidate] =
    Decoder.decodeString.emap(label => Candidate.values.find(_.label == label).toRight(s"not a candidate: $label"))

  private given Decoder[Clock] =
    Decoder.decodeString.emap(label => Clock.values.find(_.label == label).toRight(s"not a clock: $label"))

  private given Decoder[BurstStats] = (cursor: HCursor) =>
    for
      bursts   <- cursor.get[Int]("bursts")
      keys     <- cursor.get[Int]("keys")
      spacing  <- cursor.get[Double]("spacingMs")
      lastP50  <- cursor.get[Double]("lastKeyP50Ms")
      lastP95  <- cursor.get[Double]("lastKeyP95Ms")
      worstP50 <- cursor.get[Double]("worstKeyP50Ms")
      drainP50 <- cursor.get[Double]("drainP50Ms")
      drainP95 <- cursor.get[Double]("drainP95Ms")
      timedOut <- cursor.get[Int]("timedOut")
    yield BurstStats(bursts, keys, spacing, lastP50, lastP95, worstP50, drainP50, drainP95, timedOut)

  private[app] val outcomeDecoder: Decoder[Outcome] = (cursor: HCursor) =>
    cursor.downField("failed").as[Option[String]].flatMap {
      case Some(reason) => Right(Outcome.Failed(reason))
      case None =>
        for
          typing     <- cursor.get[Double]("typingP50Ms")
          typingP95  <- cursor.get[Double]("typingP95Ms")
          scale      <- cursor.get[Double]("jvmScale")
          pixels     <- cursor.get[Long]("canvasPixels")
          resolution <- cursor.get[Double]("clockResolutionMs")
          clock      <- cursor.get[Clock]("clock")
          rows       <- cursor.get[Map[String, Double]]("fullWindowMs")
          burst      <- cursor.get[Option[BurstStats]]("burst")
        yield Outcome.Measured(Workload(typing, typingP95, scale, resolution, rows, clock, pixels, burst))
    }

  private given Decoder[Outcome] = outcomeDecoder

  private given Decoder[CandidateRuns] = (cursor: HCursor) =>
    for
      candidate <- cursor.get[Candidate]("candidate")
      runs      <- cursor.get[List[Outcome]]("runs")
    yield CandidateRuns(candidate, runs)

  private given Decoder[Stored] = (cursor: HCursor) =>
    for
      _   <- cursor.get[Int]("schema").filterOrElse(_ == SchemaVersion, DecodingFailure("schema", cursor.history))
      key <- cursor.get[Key]("key")
      measuredAt <- cursor.get[Instant]("measuredAt")
      results    <- cursor.get[List[CandidateRuns]]("results")
    yield Stored(key, measuredAt, results)

  def decode(text: String): Option[Stored] =
    io.circe.parser.parse(text).toOption.flatMap(_.as[Stored].toOption)

  def load(path: Path): IO[Option[Stored]] =
    IO.blocking(new String(Files.readAllBytes(path), StandardCharsets.UTF_8))
      .map(decode)
      .handleError(_ => None)

  /** Written to a sibling file and moved into place, so a reader never sees half a result. */
  def save(path: Path, stored: Stored): IO[Unit] =
    IO.blocking {
      val directory = Option(path.toAbsolutePath.getParent).getOrElse(path.toAbsolutePath)
      val _         = Files.createDirectories(directory)
      val temporary = Files.createTempFile(directory, fileName, ".tmp")
      val _         = Files.write(temporary, encode(stored).getBytes(StandardCharsets.UTF_8))
      val _         = Files.move(temporary, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    }
