package com.serenity.state.manager

import com.serenity.rope.Balance
import com.serenity.state.models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 R1b: the readout is drawn after the caret's line, so that line repaints when the readout appears, changes or
  * goes -- the rest commits nothing else, and without it no frame would show the readout. Wherever the readout is
  * painted, the frame's own comparison of row overlays finds its row once the pane repaints.
  */
class ReadoutDamageSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val bufferId = BufferId(1)
  private val caret    = CursorPosition(1, 3)

  private val buffer =
    val base = Buffer.fromString(bufferId, "hello\nworld\n")
    base.copy(editing = EditingState(List(caret)))

  private val paneId  = PaneId(0)
  private val initial = AppState.initial

  private val base = initial.copy(
    persisted = initial.persisted.copy(
      buffers = Map(bufferId -> buffer),
      bufferOrder = List(bufferId),
      layout = initial.persisted.layout.copy(
        editorPanes = Map(paneId -> EditorPane.withBuffer(paneId, bufferId)),
        activeEditorPaneId = Some(paneId)
      ),
      focus = Focus.EditorPane(paneId)
    )
  )

  private val anchor = ReadoutAnchor(bufferId, buffer.document.contentVersion, caret, None)

  private def stateWith(item: Option[ReadoutItem], enabled: Boolean = true): AppState =
    base.copy(
      persisted = base.persisted.copy(config = base.persisted.config.withReadoutEnabled(enabled)),
      runtime = base.runtime.copy(cursorReadout = item.map(CursorReadout(anchor, _, 0)))
    )

  private val storm = Some(ReadoutItem.Enclosing("Storm"))

  private def damagedLines(before: AppState, after: AppState): Set[Int] =
    Damage.rowFactsFor(bufferId, DamageProducer.forTransition(before, after)).lines

  "The readout" should "repaint the caret's line when it appears after a rest" in {
    damagedLines(stateWith(None), stateWith(storm)) should contain(caret.line)
  }

  it should "repaint the caret's line when it goes" in {
    damagedLines(stateWith(storm), stateWith(None)) should contain(caret.line)
  }

  it should "repaint the caret's line when it says something else" in {
    damagedLines(stateWith(storm), stateWith(Some(ReadoutItem.Enclosing("Calm")))) should contain(caret.line)
  }

  it should "repaint nothing while it stays as it was" in {
    DamageProducer.forTransition(stateWith(storm), stateWith(storm)) shouldBe Damage.Nothing
  }

  it should "repaint nothing for a readout read while it is off, which never shows" in {
    DamageProducer.forTransition(stateWith(None, enabled = false), stateWith(storm, enabled = false)) shouldBe
      Damage.Nothing
  }
