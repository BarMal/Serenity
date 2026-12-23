package com.serenity.ui.accessibility

import java.awt.{Graphics, Point, Rectangle}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import javax.accessibility.{
  AccessibleContext,
  AccessibleEditableText,
  AccessibleState,
  AccessibleStateSet,
  AccessibleText
}
import javax.swing.{JButton, JComponent, JLabel, JPanel, JTextArea, JTextField}

import com.serenity.richtext.InlineAtom
import scala.annotation.tailrec

import com.serenity.rope.Rope
import com.serenity.state.models.{CursorPosition, PaneId}
import com.serenity.ui.layout.{CellMetrics, FrameGeometry, PixelRect}

/** Publishes canvas semantics as non-intercepting native Swing accessibility children.
  *
  * A document's text is not copied into its proxy on publish. The proxy keeps the document's `Rope` and fills the Swing
  * text model only once assistive technology first asks for the text (or the node's description), so a screen reader
  * that is not running costs no per-edit work proportional to the document. From that first read on, each publish
  * updates the text model eagerly, exactly as before, so the reader sees every change and its events.
  *
  * A document's character bounds and the character under a point come from `frameGeometry`, the geometry of the frame
  * on screen (#2971); text scrolled out of sight, or shown before any frame, is painted nowhere and answers nothing.
  */
final class SwingAccessibilityBridge(canvas: JComponent, frameGeometry: () => Option[FrameGeometry] = () => None):
  // Holds the last *published* snapshot purely for `describe`'s before/after text in `firePropertyChange`; the
  // focus/value diff itself lives only in `AccessibilityModel` (`AccessibilitySnapshot.announcements`) and is
  // relayed here, not recomputed.
  private val previous     = AtomicReference[Option[AccessibilitySnapshot]](None)
  private val materialized = AtomicReference[Option[(List[AccessibleNode], CellMetrics)]](None)
  private val proxies      = AtomicReference[List[JComponent & SemanticFocusProxy]](Nil)

  canvas.setLayout(null)

  /** Update native children while keeping the canvas as the sole input target. */
  def publish(snapshot: AccessibilitySnapshot, metrics: CellMetrics = CellMetrics(1, 1, 1)): Unit =
    val context          = canvas.getAccessibleContext
    val name             = snapshot.focused.map(_.name).getOrElse("Serenity editor")
    val description      = describe(snapshot)
    val priorDescription = previous.get.map(describe).orNull
    context.setAccessibleName(name)
    context.setAccessibleDescription(description)
    materialized.get match
      case Some((nodes, materializedMetrics)) if materializedMetrics == metrics && nodes == snapshot.nodes => ()
      case Some((nodes, materializedMetrics)) if materializedMetrics == metrics && sameLayout(nodes, snapshot.nodes) =>
        updateChildren(nodes, snapshot.nodes)
        materialized.set(Some((snapshot.nodes, metrics)))
      case _ =>
        replaceChildren(snapshot.nodes, metrics)
        materialized.set(Some((snapshot.nodes, metrics)))
    snapshot.announcements.foreach { announcement =>
      context.firePropertyChange(
        AccessibleContext.ACCESSIBLE_DESCRIPTION_PROPERTY,
        priorDescription,
        announcement.message
      )
    }
    previous.set(Some(snapshot))

  private def replaceChildren(nodes: List[AccessibleNode], metrics: CellMetrics): Unit =
    proxies.getAndSet(Nil).foreach(canvas.remove)
    val next = nodes.map { node =>
      val component = proxyFor(node)
      component.setName(node.id)
      component.setBounds(
        node.bounds.x * metrics.charWidth,
        node.bounds.y * metrics.lineHeight,
        node.bounds.width * metrics.charWidth,
        node.bounds.height * metrics.lineHeight
      )
      describeProxy(component, node)
      canvas.add(component)
      component
    }
    proxies.set(next)
    canvas.revalidate()
    canvas.repaint()

  private def sameLayout(materializedNodes: List[AccessibleNode], nodes: List[AccessibleNode]): Boolean =
    materializedNodes.sizeCompare(nodes) == 0 &&
      materializedNodes.lazyZip(nodes).forall { (before, after) =>
        before.id == after.id && before.role == after.role && before.bounds == after.bounds
      }

  /** Same nodes in the same places: refresh the existing proxies rather than rebuilding them, so a keystroke changing
    * the document's text costs no child removal, relayout or canvas repaint -- the proxies paint nothing.
    */
  private def updateChildren(materializedNodes: List[AccessibleNode], nodes: List[AccessibleNode]): Unit =
    proxies.get.lazyZip(materializedNodes).lazyZip(nodes).foreach { (component, before, after) =>
      val content = proxyContent(after)
      if content != proxyContent(before) then content.foreach(component.setProxyContent)
      describeProxy(component, after)
    }

  private def describeProxy(component: JComponent & SemanticFocusProxy, node: AccessibleNode): Unit =
    component.setSemanticFocused(node.focused)
    component.getAccessibleContext.setAccessibleName(node.name)
    component.setDescriptionSource(() => nodeDescription(node))

  private def proxyContent(node: AccessibleNode): Option[AccessibleValue] =
    node.role match
      case AccessibilityRole.Document | AccessibilityRole.TextField =>
        Some(node.value.getOrElse(AccessibleValue.Plain("")))
      case AccessibilityRole.Button | AccessibilityRole.Heading => Some(AccessibleValue.Plain(node.name))
      case AccessibilityRole.Status => Some(node.value.getOrElse(AccessibleValue.Plain(node.name)))
      case AccessibilityRole.Dialog | AccessibilityRole.Panel => None

  private def proxyFor(node: AccessibleNode): JComponent & SemanticFocusProxy =
    val component: JComponent & SemanticFocusProxy =
      node.role match
        case AccessibilityRole.Document                           => new TransparentTextArea
        case AccessibilityRole.Button                             => new TransparentButton
        case AccessibilityRole.TextField                          => new TransparentTextField
        case AccessibilityRole.Status | AccessibilityRole.Heading => new TransparentLabel
        case AccessibilityRole.Dialog | AccessibilityRole.Panel   => new TransparentPanel
    proxyContent(node).foreach(component.setProxyContent)
    component.setFocusable(false)
    component.setOpaque(false)
    component

  private def nodeDescription(node: AccessibleNode): String =
    val value = node.value.map(_.text).filter(_.nonEmpty).fold("")(current => s"; value=$current")
    s"id=${node.id}; role=${node.role.toString}; selected=${node.selected}; focused=${node.focused}$value"

  // A document's text stays out of the canvas description: it would have to be read on every publish, and the text
  // is what the document's own proxy exposes to assistive technology.
  private def describe(snapshot: AccessibilitySnapshot): String =
    snapshot.focused match
      case Some(node) =>
        val value = node.value
          .filter(_ => node.role != AccessibilityRole.Document)
          .map(_.text)
          .filter(_.nonEmpty)
          .fold("")(current => s": $current")
        s"${node.role.toString.toLowerCase} ${node.name}$value"
      case None => "Canvas-rendered Serenity editor"

  private trait SemanticFocusProxy:
    this: JComponent =>

    private val semanticallyFocused = AtomicBoolean(false)

    final def setSemanticFocused(focused: Boolean): Unit = semanticallyFocused.set(focused)

    def setProxyContent(content: AccessibleValue): Unit

    def setDescriptionSource(description: () => String): Unit =
      getAccessibleContext.setAccessibleDescription(description())

    final protected def withSemanticFocus(states: AccessibleStateSet): AccessibleStateSet =
      if semanticallyFocused.get then
        states.add(AccessibleState.FOCUSED)
        ()
      states

  private class TransparentPanel extends JPanel with SemanticFocusProxy:

    def setProxyContent(content: AccessibleValue): Unit = ()

    override def getAccessibleContext: AccessibleContext =
      if accessibleContext == null then
        accessibleContext = new AccessibleJPanel:
          override def getAccessibleStateSet: AccessibleStateSet =
            TransparentPanel.this.withSemanticFocus(super.getAccessibleStateSet)
      accessibleContext

    override def contains(x: Int, y: Int): Boolean                  = false
    override protected def paintComponent(graphics: Graphics): Unit = ()
    override protected def paintBorder(graphics: Graphics): Unit    = ()

  private class TransparentLabel extends JLabel with SemanticFocusProxy:

    def setProxyContent(content: AccessibleValue): Unit = setText(content.text)

    override def getAccessibleContext: AccessibleContext =
      if accessibleContext == null then
        accessibleContext = new AccessibleJLabel:
          override def getAccessibleStateSet: AccessibleStateSet =
            TransparentLabel.this.withSemanticFocus(super.getAccessibleStateSet)
      accessibleContext

    override def contains(x: Int, y: Int): Boolean                  = false
    override protected def paintComponent(graphics: Graphics): Unit = ()
    override protected def paintBorder(graphics: Graphics): Unit    = ()

  private class TransparentTextArea extends JTextArea with SemanticFocusProxy:
    private val unread            = AtomicReference[Option[AccessibleValue]](None)
    private val shown             = AtomicReference[Option[AccessibleValue]](None)
    private val beingRead         = AtomicBoolean(false)
    private val descriptionSource = AtomicReference[() => String](() => "")

    def setProxyContent(content: AccessibleValue): Unit =
      if beingRead.get then
        unread.set(None)
        show(content)
      else unread.set(Some(content))

    override def setDescriptionSource(source: () => String): Unit = descriptionSource.set(source)

    private def fillTextModel(): Unit =
      unread.getAndSet(None).foreach(show)

    /** A caret-only change leaves the text model alone: reading a whole document on every cursor move would make each
      * keystroke cost its length.
      */
    private def show(content: AccessibleValue): Unit =
      val sameText = (shown.get, content) match
        case (Some(before: AccessibleValue.DocumentText), after: AccessibleValue.DocumentText) =>
          before.sameTextAs(after)
        case _ => false
      if !sameText then setText(content.text)
      shown.set(Some(content))
      content match
        case document: AccessibleValue.DocumentText => showSelection(document)
        case _: AccessibleValue.Plain               => ()

    /** The caret goes last, so a selection made backwards reads as one: the anchor is where it started. */
    private def showSelection(document: AccessibleValue.DocumentText): Unit =
      val length                  = getDocument.getLength
      def place(offset: Int): Int = SwingAccessibilityBridge.shownOffset(document, offset).max(0).min(length)
      val caret                   = getCaret
      caret.setDot(place(document.selection.anchor))
      caret.moveDot(place(document.selection.focus))

    private def startBeingRead(): Unit =
      beingRead.set(true)
      fillTextModel()

    private def paneDocument: Option[(AccessibleValue.DocumentText, PaneId)] =
      fillTextModel()
      shown.get
        .collect { case document: AccessibleValue.DocumentText => document }
        .flatMap(document => document.pane.map(pane => (document, pane)))

    private def characterBounds(document: AccessibleValue.DocumentText, pane: PaneId, index: Int): Option[Rectangle] =
      val offset = SwingAccessibilityBridge.ropeOffset(document, index)
      for
        geometry <- frameGeometry()
        if index >= 0 && offset < document.content.weight
        rect <- SwingAccessibilityBridge.paintedCharacter(geometry, pane, document.content, offset)
      yield Rectangle(rect.xPx - getX, rect.yPx - getY, rect.widthPx, rect.heightPx)

    private def characterAt(document: AccessibleValue.DocumentText, pane: PaneId, point: Point): Option[Int] =
      val (x, y) = (point.x + getX, point.y + getY)
      for
        geometry <- frameGeometry()
        position <- geometry.positionAt(pane, x, y)
        content = document.content
        caret   = content.lineColumnToOffset(position.line, position.column)
        under =
          if caret > 0 && SwingAccessibilityBridge
                .paintedCharacter(geometry, pane, content, caret - 1)
                .exists(
                  _.contains(x, y)
                )
          then caret - 1
          else caret
        if under < content.weight
      yield SwingAccessibilityBridge.shownOffset(document, under)

    override def getText(): String =
      fillTextModel()
      super.getText()

    override def getText(offs: Int, len: Int): String =
      fillTextModel()
      super.getText(offs, len)

    override def getAccessibleContext: AccessibleContext =
      if accessibleContext == null then
        accessibleContext = new AccessibleJTextArea:
          override def getAccessibleStateSet: AccessibleStateSet =
            TransparentTextArea.this.withSemanticFocus(super.getAccessibleStateSet)

          override def getAccessibleDescription: String = descriptionSource.get.apply()

          override def getAccessibleText: AccessibleText =
            startBeingRead()
            super.getAccessibleText

          override def getAccessibleEditableText: AccessibleEditableText =
            startBeingRead()
            super.getAccessibleEditableText

          override def getCharacterBounds(index: Int): Rectangle =
            paneDocument.fold(super.getCharacterBounds(index))((document, pane) =>
              characterBounds(document, pane, index).orNull
            )

          override def getIndexAtPoint(point: Point): Int =
            paneDocument.fold(super.getIndexAtPoint(point))((document, pane) =>
              characterAt(document, pane, point).getOrElse(-1)
            )
      accessibleContext

    override def contains(x: Int, y: Int): Boolean                  = false
    override protected def paintComponent(graphics: Graphics): Unit = ()
    override protected def paintBorder(graphics: Graphics): Unit    = ()

  private class TransparentTextField extends JTextField with SemanticFocusProxy:

    def setProxyContent(content: AccessibleValue): Unit = setText(content.text)

    override def getAccessibleContext: AccessibleContext =
      if accessibleContext == null then
        accessibleContext = new AccessibleJTextField:
          override def getAccessibleStateSet: AccessibleStateSet =
            TransparentTextField.this.withSemanticFocus(super.getAccessibleStateSet)
      accessibleContext

    override def contains(x: Int, y: Int): Boolean                  = false
    override protected def paintComponent(graphics: Graphics): Unit = ()
    override protected def paintBorder(graphics: Graphics): Unit    = ()

  private class TransparentButton extends JButton with SemanticFocusProxy:

    def setProxyContent(content: AccessibleValue): Unit = setText(content.text)

    override def getAccessibleContext: AccessibleContext =
      if accessibleContext == null then
        accessibleContext = new AccessibleJButton:
          override def getAccessibleStateSet: AccessibleStateSet =
            TransparentButton.this.withSemanticFocus(super.getAccessibleStateSet)
      accessibleContext

    override def contains(x: Int, y: Int): Boolean                  = false
    override protected def paintComponent(graphics: Graphics): Unit = ()
    override protected def paintBorder(graphics: Graphics): Unit    = ()

object SwingAccessibilityBridge:

  /** Where `offset` into the document's `Rope` falls in the text a screen reader is given, which leaves out the rich
    * text placeholders that export as nothing.
    */
  private[accessibility] def shownOffset(document: AccessibleValue.DocumentText, offset: Int): Int =
    if !document.inlineAtomsAsText then offset
    else
      val before = document.content.sliceString(0, offset.max(0).min(document.content.weight))
      before.length - before.count(InlineAtom.isExportedAsNothing)

  /** The offset into the document's `Rope` of the character a screen reader sees at `shown`: the inverse of
    * `shownOffset`, stepping past the placeholders that export as nothing.
    */
  private[accessibility] def ropeOffset(document: AccessibleValue.DocumentText, shown: Int): Int =
    val weight = document.content.weight
    @tailrec def settle(offset: Int): Int =
      val skipped = document.content.sliceString(0, (offset + 1).min(weight)).count(InlineAtom.isExportedAsNothing)
      val next    = shown + skipped
      if next == offset || next >= weight then next.min(weight) else settle(next)
    if !document.inlineAtomsAsText || shown < 0 then shown else settle(shown)

  /** Where the character at `offset` is painted: its first painted row, or the caret before it for a character with no
    * width of its own, such as a line's newline.
    */
  private def paintedCharacter(geometry: FrameGeometry, pane: PaneId, content: Rope, offset: Int): Option[PixelRect] =
    val (line, column)         = content.offsetToLineColumn(offset)
    val (nextLine, nextColumn) = content.offsetToLineColumn(offset + 1)
    val from                   = CursorPosition(line, column)
    geometry.textRects(pane, from, CursorPosition(nextLine, nextColumn)).headOption.orElse(geometry.caretAt(pane, from))
