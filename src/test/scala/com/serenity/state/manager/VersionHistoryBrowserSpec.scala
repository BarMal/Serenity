package com.serenity.state.manager

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.time.ZoneOffset

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref}
import com.serenity.TestTemp
import com.serenity.command.VersionsIntent
import com.serenity.io.{FileManager, SavedDocument}
import com.serenity.rope.{Balance, Rope}
import com.serenity.session.{Version, VersionKeeper, VersionReason}
import com.serenity.state.core.EditorState
import com.serenity.state.effects.Lane
import com.serenity.state.models.*
import com.serenity.ui.widget.Loadable
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.noop.NoOpLogger

/** Version History over a keeper whose versions and failures the spec decides: what the picker lists, what a
  * highlighted row shows, and that a restore goes ahead only once the text it replaces is kept.
  */
class VersionHistoryBrowserSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def utf8(text: String): Array[Byte] = text.getBytes(StandardCharsets.UTF_8)

  private def version(at: Long, text: String, reason: VersionReason = VersionReason.Saved): (Version, Array[Byte]) =
    Version(at, reason, None, f"$at%064x", 0, Some(text.split(' ').count(_.nonEmpty))) -> utf8(text)

  /** Versions held in memory; `keep` records what it was given, or fails when `keepFails`. */
  final private class StubKeeper(held: List[(Version, Array[Byte])], keepFails: Boolean) extends VersionKeeper:
    val kept: Ref[IO, List[(VersionReason, String)]]         = Ref.unsafe(Nil)
    val names: Ref[IO, List[Option[String]]]                 = Ref.unsafe(Nil)
    def saved(document: SavedDocument): IO[Unit]             = IO.unit
    def opened(document: Path, bytes: Array[Byte]): IO[Unit] = IO.unit

    def keep(
      document: Path,
      bytes: Array[Byte],
      reason: VersionReason,
      name: Option[String],
      words: Option[Int]
    ): IO[Option[Version]] =
      if keepFails then IO.raiseError(new IllegalStateException("history is full"))
      else kept.update(_ :+ (reason -> new String(bytes, StandardCharsets.UTF_8))) >> names.update(_ :+ name).as(None)

    def versions(document: Path, count: Array[Byte] => IO[Option[Int]]): IO[List[Version]] = IO.pure(held.map(_._1))
    def read(document: Path, version: Version): IO[Array[Byte]] =
      IO.fromOption(held.collectFirst { case (`version`, bytes) => bytes })(new NoSuchElementException("not kept"))

  final private case class Fixture(
      state: Ref[IO, AppState],
      dispatched: Ref[IO, List[EffectResult]],
      notices: Ref[IO, List[String]],
      keeper: StubKeeper,
      browser: VersionHistoryBrowser,
      bufferId: BufferId
  ):
    def now: AppState                     = state.get.unsafeRunSync()
    def run(intent: VersionsIntent): Unit = browser.handle(intent).unsafeRunSync()

  private def fixture(
    text: String,
    held: List[(Version, Array[Byte])] = Nil,
    keepFails: Boolean = false,
    saved: Boolean = true
  ): Fixture =
    val path               = Files.writeString(TestTemp.directory("version-browser").resolve("chapter.txt"), text)
    val (opened, bufferId) = EditorState.createNewEmptyBuffer(AppState.initial)
    val buffer   = opened.persisted.buffers(bufferId).withEditedContent(Rope(text), List(CursorPosition(0, 0)))
    val withFile = buffer.copy(document = buffer.document.copy(filePath = Option.when(saved)(path)))
    val initial = EditorState.focusBuffer(
      EditorState.rebalancePanes(
        opened.copy(persisted = opened.persisted.copy(buffers = opened.persisted.buffers.updated(bufferId, withFile))),
        Some(bufferId)
      ),
      bufferId
    )
    val state      = Ref.unsafe[IO, AppState](initial)
    val dispatched = Ref.unsafe[IO, List[EffectResult]](Nil)
    val notices    = Ref.unsafe[IO, List[String]](Nil)
    val keeper     = StubKeeper(held, keepFails)
    val lanes = new EffectLanePort:
      def submitEffect(lane: Lane.Keyed, job: IO[Unit]): IO[Unit] = job
      def dispatchEffectResult(result: EffectResult, onApplied: AppState => IO[Unit]): IO[Unit] =
        dispatched.update(_ :+ result) >> state.update(EffectResult.reduce(_, result).state)
    val browser = new VersionHistoryBrowser(
      state.get,
      lanes,
      transition => state.update(transition),
      keeper,
      FileManager(),
      notice => notices.update(_ :+ notice.message),
      NoOpLogger.impl[IO],
      IO.pure(ZoneOffset.UTC)
    )
    Fixture(state, dispatched, notices, keeper, browser, bufferId)

  private def picker(state: AppState): Option[ListPicker] =
    state.runtime.uiSurfaces.map(_.content).collectFirst {
      case SurfaceContent.ModalWorkflow(Modal.ListPicker(found)) if found.title == VersionHistoryBrowser.PickerTitle =>
        found
    }

  private def choices(state: AppState): List[ListChoice] =
    picker(state).flatMap(_.items.toOption).fold(Nil)(_.items.toList)

  private def previews(state: AppState): List[(Buffer, Int)] =
    state.runtime.uiSurfaces.map(_.content).collect {
      case SurfaceContent.VersionPreview(_, version, line) =>
        version -> line
    }

  private val older = version(1000, "one two three four five")
  private val newer = version(2000, "one two")

  "Browsing the versions of a document" should "list them newest first, each against the text now" in {
    val f = fixture("one two three", held = List(newer, older))

    f.run(VersionsIntent.Browse)

    choices(f.now).map(_.detail) shouldBe List(Some("Saved · \u22121 word"), Some("Saved · +2 words"))
  }

  it should "say when the document has never been saved" in {
    val f = fixture("draft", saved = false)

    f.run(VersionsIntent.Browse)

    f.notices.get.unsafeRunSync() shouldBe List(VersionHistoryBrowser.notSaved.message)
    picker(f.now) shouldBe None
  }

  it should "say there are none yet for a saved document with no versions" in {
    val f = fixture("one", held = Nil)

    f.run(VersionsIntent.Browse)

    picker(f.now).map(_.items) shouldBe Some(Loadable.Empty(VersionHistoryBrowser.NothingKept))
  }

  "Highlighting a version" should "show it read-only beside the picker" in {
    val f = fixture("one two three", held = List(newer, older))
    f.run(VersionsIntent.Browse)
    val buffersBefore = f.now.persisted.buffers.keySet

    f.run(VersionsIntent.Preview(f.bufferId, VersionHistoryBrowser.idOf(older._1)))

    previews(f.now).map((buffer, line) => (buffer.document.content.collect(), line)) shouldBe
      List(("one two three four five", 0))
    f.now.persisted.buffers.keySet shouldBe buffersBefore
  }

  it should "close with the picker" in {
    val f = fixture("one two three", held = List(newer, older))
    f.run(VersionsIntent.Browse)
    f.run(VersionsIntent.Preview(f.bufferId, VersionHistoryBrowser.idOf(older._1)))

    f.run(VersionsIntent.ClosePreview)

    previews(f.now) shouldBe empty
  }

  "Restoring a version" should "keep the text it replaces first, then put the version in the buffer" in {
    val f = fixture("one two three", held = List(newer, older))

    f.run(VersionsIntent.Restore(f.bufferId, VersionHistoryBrowser.idOf(older._1)))

    f.keeper.kept.get.unsafeRunSync() shouldBe List(VersionReason.BeforeRestore -> "one two three")
    f.now.persisted.buffers(f.bufferId).document.content.collect() shouldBe "one two three four five"
  }

  it should "not touch the buffer when the text it would replace cannot be kept" in {
    val f = fixture("one two three", held = List(newer, older), keepFails = true)

    f.run(VersionsIntent.Restore(f.bufferId, VersionHistoryBrowser.idOf(older._1)))

    f.dispatched.get.unsafeRunSync() shouldBe empty
    f.now.persisted.buffers(f.bufferId).document.content.collect() shouldBe "one two three"
    f.notices.get.unsafeRunSync() shouldBe List(VersionHistoryBrowser.notKept.message)
  }

  it should "say so when the version is no longer kept" in {
    val f = fixture("one two three", held = List(newer))

    f.run(VersionsIntent.Restore(f.bufferId, VersionHistoryBrowser.idOf(older._1)))

    f.dispatched.get.unsafeRunSync() shouldBe empty
    f.notices.get.unsafeRunSync() shouldBe List(VersionHistoryBrowser.gone.message)
  }

  private def prompts(state: AppState): List[TextPrompt] =
    state.runtime.uiSurfaces.map(_.content).collect {
      case SurfaceContent.ModalWorkflow(Modal.TextPrompt(prompt)) =>
        prompt
    }

  "Naming this version" should "ask for a name for the focused document" in {
    val f = fixture("one two three")

    f.run(VersionsIntent.Name)

    prompts(f.now).map(_.purpose) shouldBe List(TextPromptPurpose.VersionName(f.bufferId))
  }

  it should "say when the document has never been saved" in {
    val f = fixture("draft", saved = false)

    f.run(VersionsIntent.Name)

    prompts(f.now) shouldBe empty
    f.notices.get.unsafeRunSync() shouldBe List(VersionHistoryBrowser.notSaved.message)
  }

  "Keeping a named version" should "keep the text being looked at, unsaved edits and all, under that name" in {
    val f = fixture("one two three")
    f.state
      .update(state =>
        state.copy(persisted =
          state.persisted.copy(buffers =
            state.persisted.buffers.updatedWith(f.bufferId)(
              _.map(_.withEditedContent(Rope("one two three, unsaved"), List(CursorPosition(0, 0))))
            )
          )
        )
      )
      .unsafeRunSync()

    f.run(VersionsIntent.KeepNamed(f.bufferId, "First draft"))

    f.keeper.kept.get.unsafeRunSync() shouldBe List(VersionReason.Named -> "one two three, unsaved")
    f.keeper.names.get.unsafeRunSync() shouldBe List(Some("First draft"))
    f.notices.get.unsafeRunSync() shouldBe List(VersionHistoryBrowser.keptAs("First draft").message)
  }

  it should "say so when it cannot be kept" in {
    val f = fixture("one two three", keepFails = true)

    f.run(VersionsIntent.KeepNamed(f.bufferId, "First draft"))

    f.notices.get.unsafeRunSync() shouldBe List(VersionHistoryBrowser.notNamed.message)
  }

end VersionHistoryBrowserSpec
