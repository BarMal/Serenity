package com.serenity.ui.renderer

import com.serenity.command.{Command, CommandIntent, SessionIntent}
import com.serenity.rope.Balance
import com.serenity.session.SessionId
import com.serenity.state.models.*
import com.serenity.ui.layout.{LayoutRect, ModalSurfaceComposition}
import com.serenity.ui.widget.TextField
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Input-method text being composed in the palette's query hides its inline completion: the completion describes the
  * query as typed so far, which the composing text is about to change.
  */
class CompletionUnderPreeditSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val toggle = ListChoice(
    "Toggle Line Numbers",
    None,
    Command.typed("t", "t", CommandIntent.Session(SessionIntent.OpenNamedSession(SessionId("t"))))
  )

  private val completing = ListPicker
    .of("Commands", List(toggle), emptyMessage = "None")
    .copy(query = Some(TextField.of("tog")), inlineCompletion = true)

  private val composition = ModalSurfaceComposition
    .forModal(Modal.ListPicker(completing), LayoutRect(0, 0, 60, 12), 1)
    .getOrElse(fail("expected a composition"))

  "A completing query" should "show its completion until input-method text is composed in it" in {
    composition.paintBoxes.exists(_.completion.isDefined) shouldBe true

    val composing = PreeditInFields.shownIn(composition, FieldPreedit(SurfaceId("picker"), "g", Nil, None))
    composing.paintBoxes.exists(_.completion.isDefined) shouldBe false
  }
