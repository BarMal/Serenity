package com.serenity.ui.accessibility

import com.serenity.richtext.InlineAtom
import com.serenity.rope.Rope
import com.serenity.state.models.PaneId

/** What a node reports as its value. A document's text is held as its `Rope` and only turned into a `String` when an
  * assistive technology (or a description of the node) actually asks for it, so projecting a document costs nothing
  * proportional to its size and two projections of unchanged text compare equal without reading either.
  */
sealed trait AccessibleValue:
  def text: String

object AccessibleValue:

  final case class Plain(text: String) extends AccessibleValue

  /** The caret (`focus`) and the other end of the selection (`anchor`), as offsets into the document's `Rope`; equal
    * when nothing is selected.
    */
  final case class TextSelection(anchor: Int, focus: Int)

  object TextSelection:
    val Start: TextSelection = TextSelection(0, 0)

  /** Equal exactly when it wraps the same `Rope` object. `Rope` is persistent, so an unedited document keeps its
    * identity from frame to frame and any edit yields a new root. Identity is used rather than
    * `Document.contentVersion` because undo restores an older document along with its older version number, after which
    * a fresh edit can reach a version that already named different text. `inlineAtomsAsText` marks a rich document,
    * whose rope holds placeholder characters that must read as the text they stand for (a soft break as a newline).
    * `pane` is the editor pane showing it, where its painted geometry is found.
    */
  final class DocumentText(
      val content: Rope,
      val inlineAtomsAsText: Boolean = false,
      val selection: TextSelection = TextSelection.Start,
      val pane: Option[PaneId] = None
  ) extends AccessibleValue:

    def text: String =
      val collected = content.collect()
      if inlineAtomsAsText then InlineAtom.asPlainText(collected) else collected

    override def equals(other: Any): Boolean =
      other match
        case that: DocumentText =>
          ((content: AnyRef) eq (that.content: AnyRef)) && inlineAtomsAsText == that.inlineAtomsAsText &&
          selection == that.selection && pane == that.pane
        case _ => false

    override def hashCode: Int = 31 * System.identityHashCode(content) + selection.hashCode

    /** Whether `other` shows the same text, whatever its caret. */
    def sameTextAs(other: DocumentText): Boolean =
      ((content: AnyRef) eq (other.content: AnyRef)) && inlineAtomsAsText == other.inlineAtomsAsText

    override def toString: String = s"DocumentText(${content.weight} chars)"

  def plain(text: Option[String]): Option[AccessibleValue] = text.map(Plain.apply)
