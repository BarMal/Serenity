package com.serenity.ui.sdl

import java.lang.foreign.{Arena, FunctionDescriptor, Linker, MemorySegment, ValueLayout}
import java.lang.invoke.{MethodHandles, MethodType}
import java.nio.file.Path
import java.util.concurrent.atomic.{AtomicLong, AtomicReference}

import scala.annotation.{tailrec, unused}

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.io.{FileDialog, FileDialogUnavailable}

/** What a file dialog reported (`SDL_DialogFileCallback`). */
private[sdl] enum DialogOutcome:
  case Chosen(paths: List[String])
  case Cancelled
  case Failed(message: String)

  /** The path the user picked. A dialog SDL could not show says so as [[FileDialogUnavailable]], so the caller offers
    * the in-app form instead.
    */
  def choice: IO[Option[Path]] = this match
    case Chosen(first :: _)      => IO(Some(Path.of(first)))
    case Chosen(Nil) | Cancelled => IO.pure(None)
    case Failed(message)         => IO.raiseError(FileDialogUnavailable(message))

private[sdl] object DialogOutcome:

  /** Reads SDL's list before the callback returns, after which SDL frees it: NULL is an error, an empty list a cancel.
    */
  def decode(fileList: MemorySegment, error: => String): DialogOutcome =
    if fileList.address() == 0L then Failed(error)
    else
      val list = fileList.reinterpret(Long.MaxValue)
      @tailrec def read(index: Long, paths: List[String]): List[String] =
        val path = list.getAtIndex(ValueLayout.ADDRESS, index)
        if path.address() == 0L then paths.reverse else read(index + 1, SdlEvent.cString(path) :: paths)
      read(0, Nil) match
        case Nil   => Cancelled
        case paths => Chosen(paths)

/** The dialogs still open, each waiting for its callback. SDL gives no way to close a dialog it has shown, so a request
  * whose fiber is cancelled is only forgotten: its callback, if one ever comes, finds nobody waiting and is dropped.
  *
  * The map is an atomic reference rather than a `Ref` because SDL calls [[receive]] from native code, which must not
  * wait on an effect.
  */
final private[sdl] class SdlDialogRequests:
  final private case class Pending(error: () => String, complete: DialogOutcome => Unit)

  private val pending = new AtomicReference(Map.empty[Long, Pending])
  private val ids     = new AtomicLong(0)

  def waiting: Int = pending.get.size

  /** Shows a dialog with `show`, handing it the `userdata` its callback will carry, and waits for that callback.
    * `error` reads SDL's error text and is called on the callback's thread, where SDL set it.
    */
  def await(show: MemorySegment => IO[Unit], error: () => String): IO[DialogOutcome] =
    IO.async[DialogOutcome] { resume =>
      IO(register(Pending(error, outcome => resume(Right(outcome))))).flatMap { id =>
        val forget = IO(withdraw(id))
        show(MemorySegment.ofAddress(id)).onError(_ => forget).as(Some(forget))
      }
    }

  /** The callback's body. It must not throw: an exception escaping an upcall ends the process. No filters are offered,
    * so the one the user picked means nothing.
    */
  def receive(userdata: MemorySegment, fileList: MemorySegment, @unused filter: Int): Unit =
    take(userdata.address()).foreach { request =>
      val outcome = Either
        .catchNonFatal(DialogOutcome.decode(fileList, request.error()))
        .valueOr(failure => DialogOutcome.Failed(Option(failure.getMessage).getOrElse(failure.toString)))
      val _ = Either.catchNonFatal(request.complete(outcome))
    }

  private def register(request: Pending): Long =
    val id = ids.incrementAndGet()
    val _  = pending.updateAndGet(_.updated(id, request))
    id

  private def withdraw(id: Long): Unit =
    val _ = pending.updateAndGet(_ - id)

  private def take(id: Long): Option[Pending] =
    pending.getAndUpdate(_ - id).get(id)

/** The callback SDL calls with a dialog's answer, as native code, and the requests it answers. */
final private[sdl] class SdlDialogCallback(val requests: SdlDialogRequests, val stub: MemorySegment)

private[sdl] object SdlDialogCallback:

  val Descriptor: FunctionDescriptor =
    FunctionDescriptor.ofVoid(ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.JAVA_INT)

  /** A callback whose code lives as long as `arena`. A dialog may answer at any time, even after the window that showed
    * it has closed, and freeing the code it returns through would crash; give it the library's own arena, since SDL can
    * call nothing once the library is unloaded.
    */
  def in(arena: Arena): SdlDialogCallback =
    val requests = SdlDialogRequests()
    val receive = MethodHandles
      .lookup()
      .findVirtual(
        classOf[SdlDialogRequests],
        "receive",
        MethodType.methodType(Void.TYPE, classOf[MemorySegment], classOf[MemorySegment], Integer.TYPE)
      )
      .bindTo(requests)
    SdlDialogCallback(requests, Linker.nativeLinker().upcallStub(receive, Descriptor, arena))

/** SDL's own file dialogs as a [[FileDialog]]: the desktop portal or zenity on Linux, the system's panel elsewhere. */
object SdlFileDialogs:

  // SDL tries the portal and then zenity unless SDL_HINT_FILE_DIALOG_DRIVER names one, and does not say which it used.
  val Description: String =
    "SDL's dialog: the desktop portal's picker, or zenity's where there is no portal (ui.file_dialog does not apply)"

  private type Show = (Sdl, MemorySegment, MemorySegment, SdlWindow, Option[String]) => Unit

  def apply(window: SdlGlWindow): FileDialog =
    val callback = window.dialogCallback
    def choose(show: Show, location: Option[String]): IO[Option[Path]] =
      callback.requests
        .await(
          userdata => window.onSdlThread(sdl => show(sdl, callback.stub, userdata, window.handle, location)),
          () => window.lastError
        )
        .flatMap(_.choice)

    FileDialog(
      description = Description,
      chooseOpenFile = folder => choose(_.showOpenFileDialog(_, _, _, _), folder.map(_.toString)),
      chooseSaveFile = (folder, name) => choose(_.showSaveFileDialog(_, _, _, _), saveLocation(folder, name)),
      chooseFolder = folder => choose(_.showOpenFolderDialog(_, _, _, _), folder.map(_.toString))
    )

  /** SDL takes one starting place, a folder or a file; a suggested name goes in the suggested folder. */
  private[sdl] def saveLocation(folder: Option[Path], name: Option[String]): Option[String] =
    (folder, name) match
      case (Some(directory), Some(file)) => Some(directory.resolve(file).toString)
      case (Some(directory), None)       => Some(directory.toString)
      case (None, file)                  => file
