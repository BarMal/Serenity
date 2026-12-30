package com.serenity.runtime

import java.lang.invoke.{MethodHandles, VarHandle}
import java.lang.reflect.{Field, Modifier}
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicReference

import scala.annotation.unused

/** What the packaged jar's `scala.runtime.LazyVals$` calls where it called `sun.misc.Unsafe` (#3225).
  *
  * Lazy vals compiled by Scala 3.0 to 3.7 -- most libraries in the jar -- keep their state in a field that `LazyVals$`
  * reads and swaps by an offset it got from Unsafe, and JDK 24 and later warn on every launch that calls Unsafe so.
  * project/LazyValsWithoutUnsafe.scala rewrites those calls in `LazyVals$` to these, which hand out an id per field
  * instead of an offset and do the reads and swaps through a `VarHandle`. A caller only ever passes the id back to
  * `LazyVals$`, so it cannot tell the two apart.
  *
  * Each method takes, first, the Unsafe instance the call it replaces was made on; it is never read. Once every library
  * is built by a Scala that does not use Unsafe for lazy vals, this file and the rewrite go together.
  */
object LazyValHandles:

  /** A field's id is its index here; a field is entered once, under [[ids]]' lock, and never removed. */
  private val handles = AtomicReference(Vector.empty[Handle])

  private val ids = ConcurrentHashMap[Field, java.lang.Long]()

  final private case class Handle(field: Field, varHandle: VarHandle):
    val isStatic: Boolean = Modifier.isStatic(field.getModifiers)

  def objectFieldOffset(@unused unsafe: AnyRef, field: Field): Long = idOf(field)

  def staticFieldOffset(@unused unsafe: AnyRef, field: Field): Long = idOf(field)

  def compareAndSwapObject(@unused unsafe: AnyRef, owner: AnyRef, id: Long, expected: AnyRef, next: AnyRef): Boolean =
    val handle = handleOf(id)
    if handle.isStatic then handle.varHandle.compareAndSet(expected, next)
    else handle.varHandle.compareAndSet(owner, expected, next)

  def compareAndSwapLong(@unused unsafe: AnyRef, owner: AnyRef, id: Long, expected: Long, next: Long): Boolean =
    val handle = handleOf(id)
    if handle.isStatic then handle.varHandle.compareAndSet(expected, next)
    else handle.varHandle.compareAndSet(owner, expected, next)

  def getLongVolatile(@unused unsafe: AnyRef, owner: AnyRef, id: Long): Long =
    val handle = handleOf(id)
    if handle.isStatic then handle.varHandle.getVolatile(): Long
    else handle.varHandle.getVolatile(owner): Long

  /** Whether no two fields were ever given one id: what the packaged jar's self-check asks. */
  def idsAreDistinct: Boolean =
    val entered = handles.get
    entered.map(_.field).distinct.size == entered.size &&
    ids.values.stream.distinct.count == ids.size.toLong

  private def idOf(field: Field): Long =
    ids.computeIfAbsent(
      field,
      entered =>
        val varHandle = MethodHandles
          .privateLookupIn(entered.getDeclaringClass, MethodHandles.lookup())
          .unreflectVarHandle(entered)
        java.lang.Long.valueOf(handles.updateAndGet(_ :+ Handle(entered, varHandle)).size - 1L)
    )

  /** `LazyVals$` has no failure channel, and an id this object never handed out means a caller made one up, which
    * Unsafe would have answered by reading or writing whatever memory the number named. Failing is the only honest
    * answer.
    */
  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  private def handleOf(id: Long): Handle =
    handles.get.lift(id.toInt).filter(_ => id >= 0 && id <= Int.MaxValue).getOrElse {
      throw IllegalArgumentException(s"LazyValHandles: $id is not an id this object handed out")
    }
