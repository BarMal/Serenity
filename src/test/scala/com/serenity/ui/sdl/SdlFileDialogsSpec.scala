package com.serenity.ui.sdl

import java.lang.foreign.{Arena, FunctionDescriptor, Linker, MemorySegment, ValueLayout}
import java.nio.file.Path

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{Deferred, IO}
import com.serenity.io.FileDialogUnavailable
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SdlFileDialogsSpec extends AnyFlatSpec with Matchers:

  /** A NULL-terminated list of UTF-8 paths, laid out the way SDL hands one to a dialog's callback. */
  private def fileList(area: Arena, paths: List[String]): MemorySegment =
    val list = area.allocate(ValueLayout.ADDRESS, paths.size.toLong + 1)
    paths.zipWithIndex.foreach((path, index) =>
      list.setAtIndex(ValueLayout.ADDRESS, index.toLong, area.allocateFrom(path))
    )
    list.setAtIndex(ValueLayout.ADDRESS, paths.size.toLong, MemorySegment.NULL)
    list

  /** What a pointer looks like when it arrives through an upcall: an address with no size. */
  private def asArrived(segment: MemorySegment): MemorySegment = MemorySegment.ofAddress(segment.address())

  private def decoded(paths: List[String]): DialogOutcome =
    val area = Arena.ofConfined()
    try DialogOutcome.decode(asArrived(fileList(area, paths)), "unused")
    finally area.close()

  "A dialog's file list" should "be a failure carrying SDL's error when SDL passes no list" in {
    DialogOutcome.decode(MemorySegment.NULL, "No portal or zenity") shouldBe DialogOutcome.Failed("No portal or zenity")
  }

  it should "be a cancel when the list is empty" in {
    decoded(Nil) shouldBe DialogOutcome.Cancelled
  }

  it should "be the chosen paths, in order, when it has any" in {
    decoded(List("/home/a.txt")) shouldBe DialogOutcome.Chosen(List("/home/a.txt"))
    decoded(List("/a", "/b", "/c")) shouldBe DialogOutcome.Chosen(List("/a", "/b", "/c"))
  }

  it should "read paths as UTF-8" in {
    decoded(List("/home/zoë/日本語.md")) shouldBe DialogOutcome.Chosen(List("/home/zoë/日本語.md"))
  }

  "A dialog's outcome" should "be the first chosen path" in {
    DialogOutcome.Chosen(List("/a", "/b")).choice.unsafeRunSync() shouldBe Some(Path.of("/a"))
  }

  it should "be nothing when the user cancels" in {
    DialogOutcome.Cancelled.choice.unsafeRunSync() shouldBe None
  }

  it should "say the dialog is unavailable when SDL could not show one, so the in-app form is offered" in {
    val raised = DialogOutcome.Failed("No portal").choice.attempt.unsafeRunSync()
    raised shouldBe Left(FileDialogUnavailable("No portal"))
  }

  "Waiting for a dialog" should "end with what the callback reports" in {
    val requests = SdlDialogRequests()
    val area     = Arena.ofShared()
    try
      val list = fileList(area, List("/picked"))
      val outcome = requests
        .await(userdata => IO(requests.receive(userdata, asArrived(list), -1)), () => "unused")
        .timeout(5.seconds)
        .unsafeRunSync()
      outcome shouldBe DialogOutcome.Chosen(List("/picked"))
      requests.waiting shouldBe 0
    finally area.close()
  }

  it should "read SDL's error on the thread the callback runs on" in {
    val requests = SdlDialogRequests()
    val program =
      for
        shown   <- Deferred[IO, MemorySegment]
        waiting <- requests.await(shown.complete(_).void, () => Thread.currentThread.getName).start
        user    <- shown.get
        callerOn <- IO.blocking {
          requests.receive(user, MemorySegment.NULL, -1)
          Thread.currentThread.getName
        }
        outcome <- waiting.joinWithNever
      yield outcome -> callerOn
    val (outcome, callerOn) = program.timeout(5.seconds).unsafeRunSync()
    outcome shouldBe DialogOutcome.Failed(callerOn)
  }

  it should "end when the callback arrives later, from another thread" in {
    val requests = SdlDialogRequests()
    val program =
      for
        shown   <- Deferred[IO, MemorySegment]
        waiting <- requests.await(shown.complete(_).void, () => "unused").start
        user    <- shown.get
        _       <- IO.blocking(requests.receive(user, MemorySegment.NULL, -1))
        outcome <- waiting.joinWithNever
      yield outcome
    program.timeout(5.seconds).unsafeRunSync() shouldBe DialogOutcome.Failed("unused")
  }

  it should "stop waiting, and forget the request, when the waiting fiber is cancelled" in {
    val requests = SdlDialogRequests()
    val program =
      for
        shown   <- Deferred[IO, MemorySegment]
        waiting <- requests.await(shown.complete(_).void, () => "unused").start
        user    <- shown.get
        before  <- IO(requests.waiting)
        _       <- waiting.cancel
        after   <- IO(requests.waiting)
        _       <- IO(requests.receive(user, MemorySegment.NULL, -1))
        outcome <- waiting.join
      yield (before, after, outcome.isCanceled)
    program.timeout(5.seconds).unsafeRunSync() shouldBe (1, 0, true)
  }

  it should "forget the request when showing the dialog fails" in {
    val requests = SdlDialogRequests()
    val failed   = requests.await(_ => IO.raiseError(new IllegalStateException("no window")), () => "unused")
    failed.attempt.unsafeRunSync().left.map(_.getMessage) shouldBe Left("no window")
    requests.waiting shouldBe 0
  }

  it should "take a second callback for the same request as nothing" in {
    val requests = SdlDialogRequests()
    val outcome = requests
      .await(
        userdata =>
          IO {
            requests.receive(userdata, MemorySegment.NULL, -1)
            requests.receive(userdata, MemorySegment.NULL, -1)
          },
        () => "first"
      )
      .timeout(5.seconds)
      .unsafeRunSync()
    outcome shouldBe DialogOutcome.Failed("first")
    requests.waiting shouldBe 0
  }

  it should "give each request its own callback" in {
    val requests = SdlDialogRequests()
    val program =
      for
        firstShown  <- Deferred[IO, MemorySegment]
        secondShown <- Deferred[IO, MemorySegment]
        first       <- requests.await(firstShown.complete(_).void, () => "first").start
        second      <- requests.await(secondShown.complete(_).void, () => "second").start
        one         <- firstShown.get
        two         <- secondShown.get
        _           <- IO(requests.receive(two, MemorySegment.NULL, -1))
        _           <- IO(requests.receive(one, MemorySegment.NULL, -1))
        outcomes    <- first.joinWithNever.both(second.joinWithNever)
      yield (one.address() == two.address(), outcomes)
    program.timeout(5.seconds).unsafeRunSync() shouldBe
      (false, (DialogOutcome.Failed("first"), DialogOutcome.Failed("second")))
  }

  "The callback SDL is given" should "ignore a request nobody is waiting for" in {
    noException should be thrownBy SdlDialogRequests().receive(MemorySegment.ofAddress(42), MemorySegment.NULL, -1)
  }

  it should "not let a failure in reading SDL's error escape into native code" in {
    val requests = SdlDialogRequests()
    val outcome = requests
      .await(
        userdata => IO(requests.receive(userdata, MemorySegment.NULL, -1)),
        () => throw new IllegalStateException("library gone")
      )
      .timeout(5.seconds)
      .unsafeRunSync()
    outcome shouldBe DialogOutcome.Failed("library gone")
  }

  it should "be callable from native code and reach the waiting request" in {
    val area     = Arena.ofShared()
    val callback = SdlDialogCallback.in(area)
    val call     = Linker.nativeLinker().downcallHandle(callback.stub, SdlDialogCallback.Descriptor)
    try
      val list = fileList(area, List("/through/native"))
      val outcome = callback.requests
        .await(userdata => IO(call.invokeExact(userdata, list, -1): Unit), () => "unused")
        .timeout(5.seconds)
        .unsafeRunSync()
      outcome shouldBe DialogOutcome.Chosen(List("/through/native"))
    finally area.close()
  }

  it should "have the C signature SDL_DialogFileCallback declares" in {
    SdlDialogCallback.Descriptor shouldBe
      FunctionDescriptor.ofVoid(ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.JAVA_INT)
  }

  "Where a save dialog starts" should "be the suggested name in the starting folder" in {
    SdlFileDialogs.saveLocation(Some(Path.of("/home/notes")), Some("todo.md")) shouldBe
      Some(Path.of("/home/notes").resolve("todo.md").toString)
  }

  it should "be the folder or the name alone when only one is known" in {
    SdlFileDialogs.saveLocation(Some(Path.of("/home/notes")), None) shouldBe Some(Path.of("/home/notes").toString)
    SdlFileDialogs.saveLocation(None, Some("todo.md")) shouldBe Some("todo.md")
    SdlFileDialogs.saveLocation(None, None) shouldBe None
  }

  "SDL's file dialogs" should "say they are SDL's, which ui.file_dialog does not choose, and how SDL finds a picker" in {
    SdlFileDialogs.Description shouldBe
      "SDL's dialog: the desktop portal's picker, or zenity's where there is no portal (ui.file_dialog does not apply)"
  }
