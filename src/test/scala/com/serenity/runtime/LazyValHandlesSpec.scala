package com.serenity.runtime

import java.util.concurrent.{CountDownLatch, Executors}

import scala.annotation.static

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

// What LazyValHandles reads and swaps is a mutable volatile field, as a lazy val compiled before Scala 3.8 keeps;
// these stand in for them.
// scalafix:off DisableSyntax
/** Fields shaped like the ones lazy vals compiled by Scala 3.0 to 3.7 keep their state in: a volatile object per value
  * since 3.3, a volatile long bitmap before it.
  */
final class LazyHolder:
  @volatile var state: AnyRef = null
  @volatile var bitmap: Long  = 0L

final class OtherHolder:
  @volatile var state: AnyRef = null

final class StaticHolder

object StaticHolder:
  @static @volatile var bitmap: Long = 0L
// scalafix:on DisableSyntax

/** The assembled jar's `scala.runtime.LazyVals$` asks this object, not `sun.misc.Unsafe`, for its field ids and for the
  * reads and swaps it makes through them, so a launch on JDK 24 and later prints no warning about Unsafe (#3225). Its
  * first argument stands where the Unsafe instance was and is never read.
  */
class LazyValHandlesSpec extends AnyFlatSpec with Matchers:

  private val noUnsafe: AnyRef = null

  private def field(owner: Class[?], name: String) = owner.getDeclaredField(name)

  "An id" should "be the same each time one field is asked for, whichever way it is asked" in {
    val first  = LazyValHandles.objectFieldOffset(noUnsafe, field(classOf[LazyHolder], "state"))
    val second = LazyValHandles.objectFieldOffset(noUnsafe, field(classOf[LazyHolder], "state"))
    first shouldBe second
  }

  it should "never be shared by two fields, of one class or of two" in {
    val ids = List(
      LazyValHandles.objectFieldOffset(noUnsafe, field(classOf[LazyHolder], "state")),
      LazyValHandles.objectFieldOffset(noUnsafe, field(classOf[LazyHolder], "bitmap")),
      LazyValHandles.objectFieldOffset(noUnsafe, field(classOf[OtherHolder], "state")),
      LazyValHandles.staticFieldOffset(noUnsafe, field(classOf[StaticHolder], "bitmap"))
    )
    ids.distinct should have size 4
    LazyValHandles.idsAreDistinct shouldBe true
  }

  "A swap of an object field" should "set it only from the value it holds" in {
    val holder = LazyHolder()
    val id     = LazyValHandles.objectFieldOffset(noUnsafe, field(classOf[LazyHolder], "state"))
    LazyValHandles.compareAndSwapObject(noUnsafe, holder, id, "other", "set") shouldBe false
    holder.state shouldBe null
    LazyValHandles.compareAndSwapObject(noUnsafe, holder, id, null, "set") shouldBe true
    holder.state shouldBe "set"
  }

  "A swap and a read of a long field" should "act on that field of that instance" in {
    val (one, two) = (LazyHolder(), LazyHolder())
    val id         = LazyValHandles.objectFieldOffset(noUnsafe, field(classOf[LazyHolder], "bitmap"))
    LazyValHandles.compareAndSwapLong(noUnsafe, one, id, 1L, 3L) shouldBe false
    LazyValHandles.compareAndSwapLong(noUnsafe, one, id, 0L, 3L) shouldBe true
    LazyValHandles.getLongVolatile(noUnsafe, one, id) shouldBe 3L
    LazyValHandles.getLongVolatile(noUnsafe, two, id) shouldBe 0L
  }

  "A static long field" should "be read and swapped whatever instance is passed" in {
    val id = LazyValHandles.staticFieldOffset(noUnsafe, field(classOf[StaticHolder], "bitmap"))
    LazyValHandles.compareAndSwapLong(noUnsafe, classOf[StaticHolder], id, 0L, 5L) shouldBe true
    LazyValHandles.getLongVolatile(noUnsafe, null, id) shouldBe 5L
  }

  "Many threads swapping one field" should "see exactly one of them succeed" in {
    val holder  = LazyHolder()
    val id      = LazyValHandles.objectFieldOffset(noUnsafe, field(classOf[LazyHolder], "state"))
    val threads = 32
    val start   = CountDownLatch(1)
    val pool    = Executors.newFixedThreadPool(threads)
    val results = (1 to threads).map { thread =>
      pool.submit(() =>
        start.await()
        LazyValHandles.compareAndSwapObject(noUnsafe, holder, id, null, s"thread $thread")
      )
    }
    start.countDown()
    val won = results.map(_.get().booleanValue).count(identity)
    pool.shutdown()
    won shouldBe 1
  }

  "An id that was never handed out" should "be refused rather than read through" in {
    an[IllegalArgumentException] should be thrownBy LazyValHandles.getLongVolatile(noUnsafe, LazyHolder(), -7L)
  }
