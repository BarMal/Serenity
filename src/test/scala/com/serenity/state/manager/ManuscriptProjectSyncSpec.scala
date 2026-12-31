package com.serenity.state.manager

import java.nio.file.Path

import com.serenity.rope.Balance
import com.serenity.state.core.EditorState
import com.serenity.state.models.*
import com.serenity.testkit.TestPaths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S4: when the book beside the document is read again -- on moving to a document in another folder, on saving
  * its `manuscript.conf`, and on opening Go to Heading, which brings stale entries up to date for the next look.
  */
class ManuscriptProjectSyncSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private def withFile(state: AppState, path: Path): (AppState, BufferId) =
    val (opened, bufferId) = EditorState.createNewEmptyBuffer(state)
    val buffer             = opened.persisted.buffers(bufferId)
    val named = opened.copy(persisted =
      opened.persisted.copy(buffers =
        opened.persisted.buffers
          .updated(bufferId, buffer.copy(document = buffer.document.copy(filePath = Some(path))))
      )
    )
    (EditorState.focusBuffer(EditorState.rebalancePanes(named, Some(bufferId)), bufferId), bufferId)

  "The book" should "be read for the folder of a document just moved to" in {
    val (state, _) = withFile(AppState.initial, TestPaths.absolute("books/night/01.md"))

    ManuscriptProjectSync.loadDue(state, AppState.initial) shouldBe Some(TestPaths.absolute("books/night"))
  }

  it should "not be read again while the document stays in the same folder" in {
    val (before, _) = withFile(AppState.initial, TestPaths.absolute("books/night/01.md"))
    val (after, _)  = withFile(before, TestPaths.absolute("books/night/02.md"))

    ManuscriptProjectSync.loadDue(after, before) shouldBe None
  }

  it should "be read again when its manuscript.conf is saved" in {
    val (withDoc, _)       = withFile(AppState.initial, TestPaths.absolute("books/night/01.md"))
    val (withConf, confId) = withFile(withDoc, TestPaths.absolute("books/night/manuscript.conf"))
    val (back, _)          = withFile(withConf, TestPaths.absolute("books/night/01.md"))
    val saved = back.copy(persisted =
      back.persisted.copy(buffers =
        back.persisted.buffers.updatedWith(confId)(_.map(b => b.copy(document = b.document.markedSaved)))
      )
    )

    ManuscriptProjectSync.loadDue(saved, back) shouldBe Some(TestPaths.absolute("books/night"))
  }

  it should "be read again when one of its sources is saved, so the book's count is up to date once it closes" in {
    val folder          = TestPaths.absolute("books/night")
    val (state, chapId) = withFile(AppState.initial, folder.resolve("01.md"))
    val book            = BookOutline(folder, Vector(BookSource(folder.resolve("01.md"), None, Right(Nil))))
    val held            = state.copy(runtime = state.runtime.copy(bookOutline = Some(book)))
    val saved = held.copy(persisted =
      held.persisted.copy(buffers =
        held.persisted.buffers.updatedWith(chapId)(_.map(b => b.copy(document = b.document.markedSaved)))
      )
    )

    ManuscriptProjectSync.loadDue(saved, held) shouldBe Some(folder)
  }

  it should "be read again when Go to Heading opens" in {
    val (state, _) = withFile(AppState.initial, TestPaths.absolute("books/night/01.md"))
    val opened     = HeadingPicker.withPickerOpened(state).getOrElse(fail("expected a picker"))

    ManuscriptProjectSync.loadDue(opened, state) shouldBe Some(TestPaths.absolute("books/night"))
  }

  it should "not be read for a document with no file" in {
    val (state, _) = EditorState.createNewEmptyBuffer(AppState.initial)

    ManuscriptProjectSync.loadDue(state, AppState.initial) shouldBe None
  }
