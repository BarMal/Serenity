package com.serenity.ui.layout

import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

import scala.collection.immutable.{HashMap, TreeMap, VectorMap}

/** An `AtomicReference[Map[K, V]]`-backed cache bounded to
  * [[com.serenity.ui.renderer.RendererFrameState.cacheCapacity]] most-recently- written entries, standing in for
  * `java.util.WeakHashMap`'s GC-driven eviction (see that constant's doc comment for why a recency bound is an
  * equivalent, and simpler, way to keep these process-wide caches from growing without limit). A manual compare-and-set
  * retry loop ([[casUpdate]]/[[casModify]]) replaces the manual `synchronized` blocks this module used to need for the
  * same "render thread isn't guaranteed to be one thread" reason -- this module was briefly `Ref[IO, ...]`-backed
  * (#1431), but every accessor forced that `IO` synchronously via `unsafeRunSync` right back out again to keep the
  * module's long-standing synchronous API, which just hid a plain in-memory CAS behind an effect type nothing here ever
  * suspended on (#1434). `AtomicReference` gives the same lock-free CAS semantics without the indirection.
  */
final private[ui] class BoundedRefCache[K, V](capacity: AtomicInteger):
  import BoundedRefCache.Entries

  private val state: AtomicReference[Entries[K, V]] = new AtomicReference(Entries.empty)

  /** Retries `f` against the current entries until its compare-and-set succeeds -- the plain-value equivalent of
    * `Ref.update`.
    */
  @annotation.tailrec
  private def casUpdate(f: Entries[K, V] => Entries[K, V]): Unit =
    val current = state.get()
    val next    = f(current)
    if !state.compareAndSet(current, next) then casUpdate(f)

  /** As [[casUpdate]], but `f` also reports a value computed alongside the transform -- the plain-value equivalent of
    * `Ref.modify`.
    */
  @annotation.tailrec
  private def casModify[A](f: Entries[K, V] => (Entries[K, V], A)): A =
    val current        = state.get()
    val (next, result) = f(current)
    if state.compareAndSet(current, next) then result else casModify(f)

  def get(key: K): Option[V] =
    state.get().values.get(key)

  /** Oldest write first. */
  def snapshot: Map[K, V] =
    state.get().inOrder

  def put(key: K, value: V): Unit =
    casUpdate(_.written(key, value).bounded(capacity.get()))

  def remove(key: K): Unit =
    casUpdate(_.without(key))

  /** Rewrites every entry at once (e.g. folding damage into several tracked identities together) rather than one key at
    * a time.
    */
  def replaceAll(f: Map[K, V] => Map[K, V]): Unit =
    modify(entries => (f(entries), ()))

  /** As [[casModify]], scoped to just the entries map, which `f` is handed oldest write first: transforms the whole map
    * and reports a value computed alongside that transform, atomically. The entries that stay keep their places and new
    * ones come last.
    */
  def modify[A](f: Map[K, V] => (Map[K, V], A)): A =
    casModify { current =>
      val (next, result) = f(current.inOrder)
      (current.rewritten(next).bounded(capacity.get()), result)
    }

  private[layout] def recencySize: Int =
    state.get().order.size

private[ui] object BoundedRefCache:

  /** `stamps` holds each key's latest write and `order` maps it back to the key, so a rewrite replaces its old stamp
    * rather than leaving it behind (#2464: `VectorMap` kept a tombstone for every key moved to the end).
    */
  final private case class Entries[K, V](
      values: HashMap[K, V],
      stamps: HashMap[K, Long],
      order: TreeMap[Long, K],
      nextStamp: Long
  ):

    lazy val inOrder: VectorMap[K, V] =
      VectorMap.from(order.valuesIterator.flatMap(key => values.get(key).map(key -> _)))

    def written(key: K, value: V): Entries[K, V] =
      val withoutOld = stamps.get(key).fold(order)(order - _)
      Entries(
        values.updated(key, value),
        stamps.updated(key, nextStamp),
        withoutOld.updated(nextStamp, key),
        nextStamp + 1
      )

    def without(key: K): Entries[K, V] =
      stamps.get(key).fold(this)(stamp => copy(values = values - key, stamps = stamps - key, order = order - stamp))

    @annotation.tailrec
    def bounded(capacity: Int): Entries[K, V] =
      if values.size <= capacity then this
      else
        order.headOption match
          case Some((_, oldest)) => without(oldest).bounded(capacity)
          case None              => this

    /** Touches only what `next` changed: a bulk rewrite usually alters an entry or two of the whole map. */
    def rewritten(next: Map[K, V]): Entries[K, V] =
      if next eq inOrder then this
      else
        val (applied, kept) = withChanges(next.iterator, this, 0)
        if kept == values.size then applied
        else values.keysIterator.filterNot(next.contains).foldLeft(applied)(_.without(_))

    // Only an identical value counts as unchanged: these caches hold whole layouts, and `==` on a rebuilt one walks
    // both.
    @annotation.tailrec
    private def withChanges(next: Iterator[(K, V)], acc: Entries[K, V], kept: Int): (Entries[K, V], Int) =
      if !next.hasNext then (acc, kept)
      else
        val (key, value) = next.next()
        values.get(key) match
          case Some(old) if sameInstance(old, value) => withChanges(next, acc, kept + 1)
          case Some(_) => withChanges(next, acc.copy(values = acc.values.updated(key, value)), kept + 1)
          case None    => withChanges(next, acc.written(key, value), kept)

  private def sameInstance(old: Any, value: Any): Boolean =
    (old, value) match
      case (oldRef: AnyRef, valueRef: AnyRef) => oldRef eq valueRef
      case _                                  => false

  private object Entries:
    def empty[K, V]: Entries[K, V] = Entries(HashMap.empty, HashMap.empty, TreeMap.empty, 0L)
