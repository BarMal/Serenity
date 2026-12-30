package com.serenity.state.manager

import java.nio.file.Path

import com.serenity.frontend.FrontendCapabilities
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class StartPageTransitionsSpec extends AnyFlatSpec with Matchers:

  private def returnedTo(capabilities: FrontendCapabilities): List[String] =
    val live  = AppState.empty.copy(runtime = AppState.empty.runtime.copy(capabilities = capabilities))
    val shown = StartPageTransitions.withStartPageShown(live, live, Nil)
    shown.startPageSurface
      .map(_.content)
      .collect { case SurfaceContent.StartPage(page) => page.actions.map(_.label) }
      .getOrElse(fail("no start page"))

  "Returning to the start page" should "offer one Open... where the frontend has a combined dialog" in {
    returnedTo(FrontendCapabilities.gui.copy(opensFileOrFolder = true)) shouldBe List("New document", "Open...")
  }

  it should "offer Open file and Open folder otherwise" in {
    returnedTo(FrontendCapabilities.gui) shouldBe List("New document", "Open file", "Open folder")
  }

  it should "list the recent folders it is given, after the fixed actions" in {
    val live   = AppState.empty
    val folder = Path.of("/work/book").toAbsolutePath.normalize
    val shown  = StartPageTransitions.withStartPageShown(live, live, Nil, List(folder))

    shown.startPageSurface
      .map(_.content)
      .collect { case SurfaceContent.StartPage(page) => page.actions.map(_.id).last }
      .getOrElse(fail("no start page")) shouldBe s"recent-folder:$folder"
  }

  private def withNotices(state: AppState, notices: Notice*): AppState =
    notices.foldLeft(state)((shown, notice) =>
      com.serenity.state.reducers.NoticeReducer.shown(shown, notice, nowNanos = 1000L)
    )

  private val kept = Notice(NoticeLevel.Info, "Kept a copy of draft.txt", hint = Some("Recover Discarded Text"))

  it should "keep the notices that were showing, so one about what was just closed is still read (#3239)" in {
    val live  = withNotices(AppState.empty, kept)
    val shown = StartPageTransitions.withStartPageShown(live, live, Nil)

    com.serenity.state.reducers.NoticeReducer.visible(shown) shouldBe List(kept)
  }

  it should "keep when each notice leaves, and give the notices ids the start page's state can go on allocating past" in {
    val live      = withNotices(AppState.empty, kept, Notice(NoticeLevel.Error, "Couldn't save notes.txt"))
    val shown     = StartPageTransitions.withStartPageShown(live, live, Nil)
    val (_, next) = shown.allocateSurfaceId

    val ids = shown.runtime.uiSurfaces.map(_.id)
    ids.distinct shouldBe ids
    ids should not contain next
    shown.runtime.uiSurfaces.map(_.content).collect { case SurfaceContent.Notice(_, expiresAt) => expiresAt } shouldBe
      live.runtime.uiSurfaces.map(_.content).collect { case SurfaceContent.Notice(_, expiresAt) => expiresAt }
  }

  it should "leave a question behind, since whatever asked it belonged to the workspace that closed" in {
    val question =
      Notice(NoticeLevel.Info, "Restart the server?", prompt = Some(NoticePrompt(NoticePromptId(1), List("Yes"))))
    val live  = withNotices(AppState.empty, question, kept)
    val shown = StartPageTransitions.withStartPageShown(live, live, Nil)

    com.serenity.state.reducers.NoticeReducer.visible(shown) shouldBe List(kept)
  }

  it should "still focus the start page" in {
    val live  = withNotices(AppState.empty, kept)
    val shown = StartPageTransitions.withStartPageShown(live, live, Nil)

    shown.persisted.focus shouldBe Focus.Surface(SurfaceId("surface-0"))
  }
