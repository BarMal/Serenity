package com.serenity.diagnostics

import java.lang.management.{ThreadInfo, ThreadMXBean}
import java.lang.reflect.Proxy
import java.nio.file.{Files, Paths}
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import java.util.concurrent.{CountDownLatch, TimeUnit}

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ShutdownWatchdogSpec extends AnyFlatSpec with Matchers:

  private def watchdog(ledger: ShutdownLedger = ShutdownLedger.recording()): ShutdownWatchdog = new ShutdownWatchdog(
    ledger
  )

  private val mainSource: String = Files.readString(Paths.get("src", "main", "scala", "Main.scala"))

  "The shutdown bounds" should "be the owner's: 10 s for the hook, with the dump 2 s before it, at 8 s" in {
    ShutdownWatchdog.HookTimeout shouldBe 10.seconds
    ShutdownWatchdog.DumpBeforeTimeout shouldBe 2.seconds
    (ShutdownWatchdog.HookTimeout - ShutdownWatchdog.DumpBeforeTimeout) shouldBe 8.seconds
  }

  it should "halt a signalled JVM 2 s after cats-effect's hook bound, so another hook cannot keep it alive" in {
    ShutdownWatchdog.SignalHaltAfter shouldBe 12.seconds
  }

  "ShutdownWatchdog.describe" should "name the open shutdown steps and give every thread's state and full stack" in {
    val text = ShutdownWatchdog.describe(
      "the hook has run for 8 s",
      List("window", "paint executor"),
      List(
        ShutdownWatchdog.ThreadSnapshot("main", daemon = false, "WAITING", List("a.B.c(B.java:1)", "a.B.d(B.java:2)")),
        ShutdownWatchdog.ThreadSnapshot("AWT-EventQueue-0", daemon = false, "RUNNABLE", Nil)
      )
    )

    val lines = text.linesIterator.toList
    lines.head shouldBe "[SHUTDOWN] the hook has run for 8 s"
    lines should contain("[SHUTDOWN] steps that started releasing and have not finished: window, paint executor")
    lines should contain("\"main\" (WAITING)")
    lines should contain("\tat a.B.c(B.java:1)")
    lines should contain("\tat a.B.d(B.java:2)")
    lines should contain("\"AWT-EventQueue-0\" (RUNNABLE)")
  }

  it should "mark a daemon thread" in {
    val text = ShutdownWatchdog.describe(
      "x",
      Nil,
      List(ShutdownWatchdog.ThreadSnapshot("io-compute-1", daemon = true, "TIMED_WAITING", Nil))
    )

    text should include("\"io-compute-1\" (TIMED_WAITING, daemon)")
  }

  it should "say so when no step is open, since that points away from a stuck release" in {
    val text = ShutdownWatchdog.describe("x", Nil, Nil)

    text should include("no step is releasing")
  }

  "ShutdownWatchdog.captureThreads" should "include the calling thread with a real stack" in {
    val mine = ShutdownWatchdog.captureThreads().find(_.name == Thread.currentThread().getName)

    mine.map(_.stack.exists(_.contains("ShutdownWatchdogSpec"))) shouldBe Some(true)
  }

  it should "ask the JVM for stacks only, as asking for lock information makes it walk the heap" in {
    val asked = new AtomicReference[Option[(Boolean, Boolean)]](None)
    val threads = Proxy
      .newProxyInstance(
        getClass.getClassLoader,
        Array(classOf[ThreadMXBean]),
        (_, method, args) =>
          if method.getName == "dumpAllThreads" then
            asked.set(Some((args(0) == java.lang.Boolean.TRUE, args(1) == java.lang.Boolean.TRUE)))
            Array.empty[ThreadInfo]
          else null
      )
      .asInstanceOf[ThreadMXBean]

    ShutdownWatchdog.captureThreads(threads) shouldBe Nil
    asked.get shouldBe Some((false, false))
  }

  "ShutdownWatchdog.armHalt" should "report and halt with the given exit code once the bound has passed" in {
    val halted     = new AtomicReference[Option[Int]](None)
    val reported   = new AtomicReference[String]("")
    val haltedHere = new CountDownLatch(1)

    watchdog()
      .armHalt(
        200.millis,
        exitCode = 70,
        report = text => reported.set(text),
        halt = code =>
          halted.set(Some(code))
          haltedHere.countDown()
      )
      .unsafeRunSync()

    haltedHere.await(5, TimeUnit.SECONDS) shouldBe true
    halted.get shouldBe Some(70)
    reported.get should include("[SHUTDOWN]")
  }

  it should "name the steps its own ledger has open" in {
    val ledger     = ShutdownLedger.recording()
    val reported   = new AtomicReference[String]("")
    val reportedIn = new CountDownLatch(1)
    ledger.started("window")

    watchdog(ledger)
      .armHalt(
        100.millis,
        70,
        text =>
          reported.set(text)
          reportedIn.countDown()
        ,
        _ => ()
      )
      .unsafeRunSync()

    reportedIn.await(5, TimeUnit.SECONDS) shouldBe true
    reported.get should include("steps that started releasing and have not finished: window")
  }

  it should "do nothing when disarmed before the bound" in {
    val halted = new AtomicReference[Option[Int]](None)

    val dog = watchdog()
    (dog.armHalt(300.millis, 70, _ => (), code => halted.set(Some(code))) *> dog.disarm).unsafeRunSync()
    Thread.sleep(900)

    halted.get shouldBe None
  }

  it should "be replaced by arming again, so only the newest bound counts" in {
    val halted = new AtomicReference[Option[Int]](None)

    val dog = watchdog()
    (dog.armHalt(300.millis, 70, _ => (), code => halted.set(Some(code))) *>
      dog.armHalt(30.seconds, 71, _ => (), code => halted.set(Some(code))))
      .unsafeRunSync()
    Thread.sleep(900)
    dog.disarm.unsafeRunSync()

    halted.get shouldBe None
  }

  it should "report the window system twice, the second after the first, before it halts" in {
    val snapshots = new AtomicInteger(0)
    val reported  = new AtomicReference[String]("")
    val haltedIn  = new CountDownLatch(1)
    val source    = (moment: String) => List(s"Window${snapshots.incrementAndGet()} $moment")

    watchdog()
      .armHalt(
        bound = 300.millis,
        exitCode = 70,
        report = reported.set,
        halt = _ => haltedIn.countDown(),
        windowState = source,
        snapshotGap = 100.millis
      )
      .unsafeRunSync()

    haltedIn.await(5, TimeUnit.SECONDS) shouldBe true
    snapshots.get shouldBe 2
    val text = reported.get
    text.indexOf("Window1") should (be >= 0 and be < text.indexOf("Window2"))
  }

  it should "still report and halt when the window system cannot be read" in {
    val reported = new AtomicReference[String]("")
    val haltedIn = new CountDownLatch(1)

    watchdog()
      .armHalt(
        bound = 200.millis,
        exitCode = 70,
        report = reported.set,
        halt = _ => haltedIn.countDown(),
        windowState = _ => throw new IllegalStateException("no toolkit"),
        snapshotGap = 50.millis
      )
      .unsafeRunSync()

    haltedIn.await(5, TimeUnit.SECONDS) shouldBe true
    reported.get should include("window state unavailable: no toolkit")
  }

  it should "not halt when disarmed while the window system is being read, even if that read swallows the interrupt" in {
    val halted   = new AtomicReference[Option[Int]](None)
    val reading  = new CountDownLatch(1)
    val disarmed = new CountDownLatch(1)
    val finished = new CountDownLatch(1)
    val reported = new AtomicInteger(0)
    val dog      = watchdog()
    val swallowsInterrupt = (_: String) =>
      reading.countDown()
      try disarmed.await()
      catch case _: InterruptedException => ()
      Nil

    dog
      .armHalt(
        bound = 50.millis,
        exitCode = 70,
        report = _ =>
          reported.incrementAndGet()
          finished.countDown()
        ,
        halt = code =>
          halted.set(Some(code))
          finished.countDown()
        ,
        windowState = swallowsInterrupt,
        snapshotGap = 50.millis
      )
      .unsafeRunSync()
    reading.await(5, TimeUnit.SECONDS) shouldBe true
    dog.disarm.unsafeRunSync()
    disarmed.countDown()

    finished.await(1, TimeUnit.SECONDS) shouldBe false
    halted.get shouldBe None
    reported.get shouldBe 0
  }

  "Main" should "bound the shutdown hook, dump before it runs out, and halt a quit that does not finish" in {
    mainSource should include("ShutdownWatchdog.withHookTimeout(")
    mainSource should include("watchdog.installSignalDump()")
    mainSource should include("watchdog.armHalt(")
    mainSource should include("watchdog.armHalt(windowState = host.shutdownState)")
  }

  it should "disarm the halt before a restart, since the next editor runs in the same JVM" in {
    val restart = mainSource.substring(mainSource.indexOf("case Some(mode) =>"))

    restart.indexOf("watchdog.disarm") should (be >= 0 and be < restart.indexOf("launchUntilSettled("))
  }
