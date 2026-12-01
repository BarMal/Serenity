package com.serenity.ui.renderer

import cats.syntax.semigroup.*
import com.serenity.state.models.Damage

/** Pure accumulation logic behind the renderer's damage tracking. `RendererFrameState` calls these functions every
  * frame, and `planFrame` scopes its paint from the `Damage` they accumulate instead of from a structural diff of full
  * frame descriptions (`#999`; see `DamageProducer`'s doc comment for what produces the `Damage`).
  *
  * Two independent accumulators track the two independent comparisons `planFrame` makes:
  *
  *   - '''Per buffer''' (`accumulateBuffers`/`observeBufferDraw`): "what changed since this specific pixel buffer was
  *     last drawn into." Necessary because `SwingWindowImageSupport.ReusableImagePool` alternates between two images,
  *     so a buffer's own damage history spans however many frames it has been sitting unused, not just the one frame
  *     immediately prior -- accumulating via `Damage`'s `Monoid` across that whole span is exactly what a
  *     `Map[K, Damage]` keyed by buffer identity gives for free.
  *   - '''Screen''' (`accumulateScreen`/`observeScreenPublish`): "what changed since the currently-displayed image was
  *     published." Exactly one buffer is ever on screen at a time, so this needs only one `Damage` value, reset each
  *     time a frame is actually published rather than per buffer identity.
  *
  * Every operation here is a pure function over immutable values so the accumulation semantics can be proven correct in
  * isolation; the mutable state they act on lives in `RendererFrameState`.
  */
object DamageAccumulator:

  /** Folds `damage` into every buffer identity already being tracked, via `Damage`'s `Monoid`. An identity not yet
    * tracked is left absent -- only [[observeBufferDraw]] starts tracking one, at the point it is first drawn into, so
    * accumulation before that point has nothing to attach to.
    */
  def accumulateBuffers[K](tracked: Map[K, Damage], damage: Damage): Map[K, Damage] =
    if damage == Damage.Nothing then tracked
    else tracked.view.mapValues(_ |+| damage).toMap

  /** The damage accumulated for `identity` since it was last drawn into (`Damage.Nothing` if never seen before), and
    * the updated tracking map with `identity` reset to `Damage.Nothing` -- and, if this is the first time `identity`
    * appears, now present so future [[accumulateBuffers]] calls reach it.
    */
  def observeBufferDraw[K](tracked: Map[K, Damage], identity: K): (Damage, Map[K, Damage]) =
    val damage = tracked.getOrElse(identity, Damage.Nothing)
    (damage, tracked.updated(identity, Damage.Nothing))

  /** Folds `damage` into the screen's accumulated damage since its last publish. */
  def accumulateScreen(current: Damage, damage: Damage): Damage =
    current |+| damage

  /** The damage accumulated since the screen was last published, and the reset (`Damage.Nothing`) value to store going
    * forward.
    */
  def observeScreenPublish(current: Damage): (Damage, Damage) =
    (current, Damage.Nothing)
