package com.serenity.diagnostics

import java.util.Locale
import java.util.concurrent.CompletableFuture
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}

/** One keystroke's journey to the screen, in pipeline order. Each stage ends at the point its label names the start of
  * the next: queued on the event thread, taken by the input loop, its dispatch started, applied to the state, its
  * damage emitted, the render loop waking for it, the frame deadline passing, the frame reading the model, the frame
  * published for painting, the paint starting and the paint ending.
  */
enum LatencyStage(val label: String):
  case EdtToEnqueue   extends LatencyStage("edt_to_enqueue")
  case Queue          extends LatencyStage("queue")
  case Dispatch       extends LatencyStage("dispatch")
  case Apply          extends LatencyStage("apply")
  case Damage         extends LatencyStage("damage")
  case FrameWait      extends LatencyStage("frame_wait")
  case PacingWait     extends LatencyStage("pacing_wait")
  case PreRender      extends LatencyStage("pre_render")
  case Render         extends LatencyStage("render")
  case PublishToPaint extends LatencyStage("publish_to_paint")
  case Paint          extends LatencyStage("paint")

/** The parts of a stage a keystroke waited through, which are inside the stages above rather than after them: what its
  * batch spent applying (reading the input, stepping a typed key, applying another event, placing the caret, committing
  * a run), and what its frame spent on layout, drawing and flushing. A keystroke waits for the whole batch and the
  * whole frame it is in, so each carries that batch's and that frame's figures. A layer's paint splits into Skiko's
  * draw cycle and the hop of its end to the event thread, which add up to the keystroke's own `paint`.
  */
enum LatencySplit(val label: String):
  case ApplyDecode      extends LatencySplit("apply_decode")
  case ApplyTypedStep   extends LatencySplit("apply_typed_step")
  case ApplyEvent       extends LatencySplit("apply_event")
  case ApplyPlacement   extends LatencySplit("apply_placement")
  case ApplyTypedCommit extends LatencySplit("apply_typed_commit")
  case RenderLayout     extends LatencySplit("render_layout")
  case RenderDraw       extends LatencySplit("render_draw")
  case RenderFlush      extends LatencySplit("render_flush")
  case RenderHandOver   extends LatencySplit("render_hand_over")
  case PaintCycle       extends LatencySplit("paint_cycle")
  case PaintHop         extends LatencySplit("paint_hop")
  case PaintFlush       extends LatencySplit("paint_flush")
  case PaintSwap        extends LatencySplit("paint_swap")

object LatencySplit:

  def ofPhase(phase: FramePhase): Option[LatencySplit] = phase match
    case FramePhase.ApplyDecode      => Some(ApplyDecode)
    case FramePhase.ApplyTypedStep   => Some(ApplyTypedStep)
    case FramePhase.ApplyEvent       => Some(ApplyEvent)
    case FramePhase.ApplyPlacement   => Some(ApplyPlacement)
    case FramePhase.ApplyTypedCommit => Some(ApplyTypedCommit)
    case FramePhase.RenderLayout     => Some(RenderLayout)
    case FramePhase.RenderDraw       => Some(RenderDraw)
    case FramePhase.RenderFlush      => Some(RenderFlush)
    case FramePhase.RenderHandOver   => Some(RenderHandOver)
    case _                           => None

/** A keystroke's monotonic stamps (nanoseconds) up to its damage reaching the render loop. `whenToEdtMs` is the gap
  * between the OS event time (`KeyEvent.getWhen`) and the event thread receiving it, on the wall clock that `getWhen`
  * uses, so it stays outside the monotonic total.
  */
final case class KeyStamps(
    seq: Long,
    whenToEdtMs: Long,
    receivedAt: Long,
    enqueuedAt: Option[Long] = None,
    dequeuedAt: Option[Long] = None,
    applyStartedAt: Option[Long] = None,
    appliedAt: Option[Long] = None,
    damagedAt: Option[Long] = None,
    splits: Map[LatencySplit, Long] = Map.empty,
    commit: Option[Long] = None
)

/** One fast frame's stamps, and the keystrokes it shows: those in the commit it read, or, where commits are not known,
  * those whose damage had landed when it read the model.
  */
final case class FrameStamps(
    wokeAt: Long,
    keys: Vector[KeyStamps] = Vector.empty,
    deadlineAt: Option[Long] = None,
    modelReadAt: Option[Long] = None,
    publishedAt: Option[Long] = None,
    paintStartedAt: Option[Long] = None,
    splits: Map[LatencySplit, Long] = Map.empty,
    read: Option[Long] = None
):
  /** Whether this frame read the model at or after `commit`, so that it shows what that commit changed. */
  def readCommit(commit: Long): Boolean = read.exists(commit <= _)

/** A frame that has been painted, kept for a keystroke stamped applied only afterwards whose commit it read. */
final case class PaintedFrame(frame: FrameStamps, finishedAt: Long, source: PaintSource)

final case class KeyLatency(
    seq: Long,
    whenToEdtMs: Long,
    stageNanos: Vector[Long],
    totalNanos: Long,
    splits: Map[LatencySplit, Long] = Map.empty,
    frameWokeAt: Long = 0L,
    paintedBy: Option[PaintSource] = None
):

  def stage(stage: LatencyStage): Long = stageNanos.lift(stage.ordinal).getOrElse(0L)

  /** What the user waited: `total` starts when the event thread receives the key, so the gap before that is added. */
  def keyToScreenNanos: Long = totalNanos + whenToEdtMs * 1_000_000L

  def logLine: String =
    val stages = LatencyStage.values.toList.map(stage => s"${stage.label}=${KeyLatency.millis(this.stage(stage))}")
    val parts = LatencySplit.values.toList.flatMap(split =>
      splits.get(split).map(nanos => s" ${split.label}=${KeyLatency.millis(nanos)}")
    )
    s"[LATENCY] seq=$seq when_to_edt=$whenToEdtMs ${stages.mkString(" ")} total=${KeyLatency.millis(totalNanos)}" +
      s"${parts.mkString} ms"

object KeyLatency:
  private val NanosPerMs = 1_000_000.0

  private[diagnostics] def millis(nanos: Long): String = String.format(Locale.ROOT, "%.2f", nanos / NanosPerMs)

  /** Stamps can land out of order across threads (a frame may wake before a keystroke's damage lands, and still read
    * it), so each stage runs from the furthest point reached so far: a stage the keystroke overtook, or never passed
    * through, counts as zero, and the stages always add up to the total.
    */
  def of(key: KeyStamps, frame: FrameStamps, paintFinishedAt: Long, paintedBy: Option[PaintSource] = None): KeyLatency =
    val stageEnds = Vector(
      key.enqueuedAt,
      key.dequeuedAt,
      key.applyStartedAt,
      key.appliedAt,
      key.damagedAt,
      Some(frame.wokeAt),
      frame.deadlineAt,
      frame.modelReadAt,
      frame.publishedAt,
      frame.paintStartedAt,
      Some(paintFinishedAt)
    )
    val (_, stages) = stageEnds.foldLeft((key.receivedAt, Vector.empty[Long])) {
      case ((reached, durations), end) =>
        val next = end.fold(reached)(_.max(reached))
        (next, durations :+ (next - reached))
    }
    KeyLatency(key.seq, key.whenToEdtMs, stages, stages.sum, key.splits ++ frame.splits, frame.wokeAt, paintedBy)

  /** `hopNanos` is how long the paint's end took to reach the event thread; the rest of the keystroke's paint is the
    * draw cycle.
    */
  def withPaintHop(latency: KeyLatency, hopNanos: Long): KeyLatency =
    val paint = latency.stage(LatencyStage.Paint)
    val hop   = PaintSplit.hopWithin(paint, hopNanos)
    latency.copy(splits = latency.splits ++ Map(LatencySplit.PaintCycle -> (paint - hop), LatencySplit.PaintHop -> hop))

  /** `swapNanos` is how long a GL window's swap took, any wait for vsync inside it; the rest of the keystroke's paint
    * is the frame composited and flushed before it.
    */
  def withPaintSwap(latency: KeyLatency, swapNanos: Long): KeyLatency =
    val paint = latency.stage(LatencyStage.Paint)
    val swap  = PaintSplit.hopWithin(paint, swapNanos)
    latency.copy(splits =
      latency.splits ++ Map(LatencySplit.PaintFlush -> (paint - swap), LatencySplit.PaintSwap -> swap)
    )

/** The keystrokes painted during one report window, and how many were drawn by a frame that changed nothing visible. */
final case class LatencyWindow(elapsedMs: Double, keys: Vector[KeyLatency], unpainted: Int, backend: String = ""):
  import LatencyWindow.NanosPerMs

  def stats: List[(String, PhaseStats)] =
    if keys.isEmpty then Nil
    else
      ("when_to_edt" -> PhaseStats.of(keys.map(_.whenToEdtMs * NanosPerMs))) ::
        LatencyStage.values.toList.map(stage => stage.label -> PhaseStats.of(keys.map(_.stage(stage)))) :::
        List(
          "total"         -> PhaseStats.of(keys.map(_.totalNanos)),
          "key_to_screen" -> PhaseStats.of(keys.map(_.keyToScreenNanos))
        ) :::
        LatencySplit.values.toList
          .filter(split => keys.exists(_.splits.contains(split)))
          .map(split => split.label -> PhaseStats.of(keys.map(_.splits.getOrElse(split, 0L))))

  def summaryLine: String =
    val window = String.format(Locale.ROOT, "%.1f", elapsedMs / 1000.0)
    val parts = stats.map {
      case (label, stats) =>
        String.format(Locale.ROOT, "%s p50=%.2f p95=%.2f", label, stats.p50Ms, stats.p95Ms)
    }
    val body = if parts.isEmpty then "no keystrokes" else s"${parts.mkString(" | ")} ms"
    val paintedBy =
      Option(PaintSource.describe(keys.flatMap(_.paintedBy).groupMapReduce(identity)(_ => 1)(_ + _)))
        .filter(_.nonEmpty)
        .fold("")(described => s" painted_by $described")
    s"[LATENCY] summary${PresentPoint.tag(backend)} window=${window}s keys=${keys.size} unpainted=$unpainted$paintedBy | $body"

  def logLines: Vector[String] = keys.map(_.logLine) :+ summaryLine

object LatencyWindow:
  private val NanosPerMs = 1_000_000L

/** Keystrokes and frames in flight, plus what completed since the last drain.
  *
  * Keystrokes travel the event thread and the input loop in arrival order, so each stage stamps the oldest keystrokes
  * not yet past it rather than tracking them by identity.
  */
final case class KeyLatencyState(
    windowStartNanos: Long,
    nextSeq: Long,
    keys: Vector[KeyStamps],
    dispatchStartedAt: Option[Long],
    frame: Option[FrameStamps],
    presented: Vector[FrameStamps],
    completed: Vector[KeyLatency],
    unpainted: Int,
    applySplit: Map[LatencySplit, Long] = Map.empty,
    painted: Vector[PaintedFrame] = Vector.empty
):
  import KeyLatencyState.*

  def keyReceived(whenToEdtMs: Long, now: Long): KeyLatencyState =
    copy(keys = (keys :+ KeyStamps(nextSeq, whenToEdtMs, now)).takeRight(MaxTrackedKeys), nextSeq = nextSeq + 1)

  def keyEnqueued(now: Long): KeyLatencyState =
    val index = keys.lastIndexWhere(_.enqueuedAt.isEmpty)
    keys.lift(index).fold(this)(key => copy(keys = keys.updated(index, key.copy(enqueuedAt = Some(now)))))

  def keysDequeued(count: Int, now: Long): KeyLatencyState =
    copy(keys = stampOldest(keys, count)(_.dequeuedAt.isEmpty)(_.copy(dequeuedAt = Some(now))))

  def dispatchStarted(now: Long): KeyLatencyState = copy(dispatchStartedAt = Some(now), applySplit = Map.empty)

  def applyStageMeasured(split: LatencySplit, nanos: Long): KeyLatencyState =
    copy(applySplit = applySplit.updated(split, applySplit.getOrElse(split, 0L) + nanos))

  /** `commit` is the model commit the keystrokes landed in, when the caller knows it: a frame that read that commit or
    * a later one shows them, even one that read it before this stamp (#3039).
    */
  def keysApplied(count: Int, now: Long, commit: Option[Long] = None): KeyLatencyState =
    val startedAt = dispatchStartedAt.getOrElse(now)
    copy(keys =
      stampOldest(keys, count)(_.appliedAt.isEmpty)(
        _.copy(applyStartedAt = Some(startedAt), appliedAt = Some(now), splits = applySplit, commit = commit)
      )
    ).placedAfterTheirRead

  /** Keystrokes stamped with a commit that a frame already read join the earliest such frame: painted, presented or
    * under way.
    */
  private def placedAfterTheirRead: KeyLatencyState =
    keys.foldLeft(this)((state, key) => key.commit.fold(state)(commit => state.placed(key, commit)))

  private def placed(key: KeyStamps, commit: Long): KeyLatencyState =
    val rest = keys.filterNot(_.seq == key.seq)
    painted.find(_.frame.readCommit(commit)) match
      case Some(shown) =>
        copy(
          keys = rest,
          completed = (completed :+ KeyLatency.of(key, shown.frame, shown.finishedAt, Some(shown.source)))
            .takeRight(MaxCompletedKeys)
        )
      case None =>
        presented.indexWhere(_.readCommit(commit)) match
          case -1 =>
            frame
              .filter(current => current.modelReadAt.isDefined && current.readCommit(commit))
              .fold(this)(current => copy(keys = rest, frame = Some(current.copy(keys = current.keys :+ key))))
          case index =>
            copy(
              keys = rest,
              presented = presented.updated(index, presented(index).copy(keys = presented(index).keys :+ key))
            )

  def damageEmitted(now: Long): KeyLatencyState =
    copy(keys =
      keys.map(key => if key.appliedAt.isDefined && key.damagedAt.isEmpty then key.copy(damagedAt = Some(now)) else key)
    )

  def frameWoke(now: Long): KeyLatencyState = copy(frame = Some(FrameStamps(now)))

  def frameDeadlineReached(now: Long): KeyLatencyState = copy(frame = frame.map(_.copy(deadlineAt = Some(now))))

  /** `read` is the model commit the frame read, when the caller knows it: the frame then shows exactly the keystrokes
    * of that commit and earlier ones, and is kept even with none so far, for a keystroke stamped applied after the
    * read. Without it, a frame shows the keystrokes whose damage had landed, and one that picks up none is dropped
    * here.
    */
  def frameModelRead(now: Long, read: Option[Long] = None): KeyLatencyState =
    def shows(key: KeyStamps): Boolean =
      key.commit.zip(read).fold(key.damagedAt.isDefined)((commit, seen) => commit <= seen)
    val (shown, waiting) = keys.partition(shows)
    if frame.isEmpty then this
    else if shown.isEmpty && read.isEmpty then copy(frame = None)
    else copy(keys = waiting, frame = frame.map(_.copy(keys = shown, modelReadAt = Some(now), read = read)))

  /** The frame's render stages are known once it has rendered, which can be after a keystroke it showed was painted, so
    * they reach those already-finished keystrokes too.
    */
  def frameStaged(splits: Map[LatencySplit, Long]): KeyLatencyState =
    frame.fold(this) { current =>
      copy(
        frame = Some(current.copy(splits = splits)),
        completed = completed.map(key =>
          if key.frameWokeAt == current.wokeAt then key.copy(splits = key.splits ++ splits) else key
        )
      )
    }

  def framePublished(now: Long): KeyLatencyState =
    copy(frame = frame.map(current => current.copy(publishedAt = current.publishedAt.orElse(Some(now)))))

  def frameEnded: KeyLatencyState =
    frame.fold(this) { current =>
      if current.keys.isEmpty && (current.read.isEmpty || current.publishedAt.isEmpty) then copy(frame = None)
      else if current.publishedAt.isDefined then
        val kept = (presented :+ current).takeRight(MaxPresentedFrames)
        copy(frame = None, presented = kept, unpainted = unpainted + droppedKeys(presented :+ current, kept))
      else copy(frame = None, unpainted = unpainted + current.keys.size)
    }

  /** A paint shows the latest published image, so it shows every frame published before it started. */
  def paintStarted(now: Long): KeyLatencyState =
    def mark(published: FrameStamps): FrameStamps =
      published.copy(paintStartedAt = published.paintStartedAt.orElse(Some(now)))
    copy(
      presented = presented.map(mark),
      frame = frame.map(current => if current.publishedAt.isDefined then mark(current) else current)
    )

  def paintFinished(
    now: Long,
    source: PaintSource,
    hopNanos: Option[Long] = None,
    swapNanos: Option[Long] = None
  ): KeyLatencyState =
    val (painted, waiting) = presented.partition(_.paintStartedAt.isDefined)
    val paintedCurrent     = frame.filter(_.paintStartedAt.isDefined)
    val finished =
      (painted ++ paintedCurrent).flatMap(shown =>
        shown.keys
          .map(KeyLatency.of(_, shown, now, Some(source)))
          .map(latency => hopNanos.fold(latency)(KeyLatency.withPaintHop(latency, _)))
          .map(latency => swapNanos.fold(latency)(KeyLatency.withPaintSwap(latency, _)))
      )
    val nowPainted =
      (this.painted ++ (painted ++ paintedCurrent).filter(_.read.isDefined).map(PaintedFrame(_, now, source)))
        .takeRight(MaxPaintedFrames)
    copy(
      presented = waiting,
      frame =
        frame.map(current => if current.paintStartedAt.isDefined then current.copy(keys = Vector.empty) else current),
      completed = (completed ++ finished).takeRight(MaxCompletedKeys),
      painted = nowPainted
    )

  def window(now: Long): LatencyWindow = LatencyWindow((now - windowStartNanos) / 1_000_000.0, completed, unpainted)

  def nextWindow(now: Long): KeyLatencyState = copy(windowStartNanos = now, completed = Vector.empty, unpainted = 0)

object KeyLatencyState:
  /** Bounds the trace when a keystroke never reaches a frame, or a frontend never paints. */
  val MaxTrackedKeys     = 1024
  val MaxPresentedFrames = 16
  val MaxCompletedKeys   = 4096
  val MaxPaintedFrames   = 4

  def start(now: Long): KeyLatencyState =
    KeyLatencyState(now, 0L, Vector.empty, None, None, Vector.empty, Vector.empty, 0)

  private def stampOldest(keys: Vector[KeyStamps], count: Int)(waiting: KeyStamps => Boolean)(
    stamp: KeyStamps => KeyStamps
  ): Vector[KeyStamps] =
    val (_, stamped) = keys.foldLeft((count, Vector.empty[KeyStamps])) {
      case ((left, done), key) =>
        if left > 0 && waiting(key) then (left - 1, done :+ stamp(key)) else (left, done :+ key)
    }
    stamped

  private def droppedKeys(all: Vector[FrameStamps], kept: Vector[FrameStamps]): Int =
    all.map(_.keys.size).sum - kept.map(_.keys.size).sum

/** Per-keystroke latency tracing (`ui.render.latency_trace`), recorded from whichever thread reaches each stage. Every
  * hook is a single flag read while tracing is off, so the pipeline behaves and allocates exactly as without it.
  */
final class KeyLatencyTrace(
    clock: () => Long = () => System.nanoTime(),
    wallClock: () => Long = () => System.currentTimeMillis(),
    backend: String = ""
):
  private val enabled = new AtomicBoolean(false)
  private val kept    = new AtomicBoolean(false)
  private val state   = new AtomicReference(KeyLatencyState.start(clock()))

  def isEnabled: Boolean = kept.get() || enabled.get()

  /** Completes when a paint that shows a traced keystroke has finished, and stays complete (the start-up probe, #2420,
    * waits on it). It is decided from the state that paint produced, so draining the window cannot lose it.
    */
  val firstKeyPainted: CompletableFuture[Unit] = new CompletableFuture[Unit]()

  /** Starts from an empty trace either way, so nothing half-recorded before a toggle is reported after it. */
  def setEnabled(on: Boolean): Unit =
    if !kept.get() then state.set(KeyLatencyState.start(clock()))
    enabled.set(on)

  /** Traces from here on whatever [[setEnabled]] says, for the start-up probe: the setting is first applied after the
    * first frame, by when the probe has typed the key it waits for.
    */
  def keepOn(): Unit =
    state.set(KeyLatencyState.start(clock()))
    kept.set(true)

  private def update(transition: (KeyLatencyState, Long) => KeyLatencyState): Unit =
    val now = clock()
    val _   = state.updateAndGet(transition(_, now))

  /** `whenMillis` is the event's `KeyEvent.getWhen`. */
  def keyReceived(whenMillis: Long): Unit =
    if isEnabled then
      val whenToEdt = wallClock() - whenMillis
      update(_.keyReceived(whenToEdt, _))

  /** A key its window system stamped on a clock comparable with this one, `agoNanos` before this call. */
  def keySent(agoNanos: Long): Unit =
    if isEnabled then update((current, now) => current.keyReceived(0L, now - agoNanos.max(0L)))

  def keyEnqueued(): Unit            = if isEnabled then update(_.keyEnqueued(_))
  def keysDequeued(count: Int): Unit = if isEnabled then update(_.keysDequeued(count, _))
  def dispatchStarted(): Unit        = if isEnabled then update(_.dispatchStarted(_))

  /** `commit` is the model commit the keystrokes landed in, where the caller knows it. */
  def keysApplied(count: Int, commit: Option[Long] = None): Unit =
    if isEnabled then update(_.keysApplied(count, _, commit))

  /** Adds `nanos` to a stage of the dispatch under way, for the keystrokes it goes on to apply. */
  def applyStageMeasured(split: LatencySplit, nanos: Long): Unit =
    if isEnabled then update((current, _) => current.applyStageMeasured(split, nanos))

  /** The render stages of the frame under way, for the keystrokes it shows. */
  def frameStaged(splits: Map[LatencySplit, Long]): Unit =
    if isEnabled then update((current, _) => current.frameStaged(splits))

  def damageEmitted(): Unit        = if isEnabled then update(_.damageEmitted(_))
  def frameWoke(): Unit            = if isEnabled then update(_.frameWoke(_))
  def frameDeadlineReached(): Unit = if isEnabled then update(_.frameDeadlineReached(_))

  /** `read` is the model commit the frame read, where the caller knows it. */
  def frameModelRead(read: Option[Long] = None): Unit = if isEnabled then update(_.frameModelRead(_, read))
  def framePublished(): Unit                          = if isEnabled then update(_.framePublished(_))
  def frameEnded(): Unit                              = if isEnabled then update((current, _) => current.frameEnded)
  def paintStarted(source: PaintSource = PaintSource.Canvas): Unit =
    if isEnabled && source.shows then update(_.paintStarted(_))

  def paintFinished(
    source: PaintSource = PaintSource.Canvas,
    hopNanos: Option[Long] = None,
    swapNanos: Option[Long] = None
  ): Unit =
    if isEnabled && source.shows then
      val now = clock()
      if state.updateAndGet(_.paintFinished(now, source, hopNanos, swapNanos)).completed.nonEmpty then
        firstKeyPainted.complete(()): Unit

  private[serenity] def pendingKeys: Vector[KeyStamps] = state.get().keys

  /** The keystrokes painted since the previous drain, starting a new window. */
  def drain(): LatencyWindow =
    val now      = clock()
    val previous = state.getAndUpdate(_.nextWindow(now))
    previous.window(now).copy(backend = backend)
