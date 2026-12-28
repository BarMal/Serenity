package com.serenity.ui.accessibility.tree

import com.serenity.ui.accessibility.{AccessibilityRole, AccessibilitySnapshot, AccessibleNode, AccessibleValue}
import com.serenity.ui.layout.{CellMetrics, FrameGeometry, PixelRect}

/** What a native screen-reader library has been told, and so what the next [[AccessibilitySnapshot]] changes. Pure: the
  * library, its thread and when to ask are the caller's. Focus and status announcements are left to the library, which
  * raises them from the focus and from status nodes.
  */
final class ScreenReaderTree private (
    ids: Map[ScreenReaderTree.Key, TreeNodeId],
    documents: Map[ScreenReaderTree.Key, DocumentRuns],
    nodes: Map[TreeNodeId, TreeNode],
    focus: TreeNodeId,
    unused: TreeNodeId
):
  import ScreenReaderTree.*

  /** The whole tree, for a screen reader that has just connected. */
  def whole: TreeUpdate = TreeUpdate(nodes.toVector ++ documents.values.flatMap(_.nodes), focus)

  /** The tree after `snapshot`, painted as `frame`, and the nodes that differ from this one. */
  def next(snapshot: AccessibilitySnapshot, frame: FrameGeometry): Step =
    val keyed               = withKeys(snapshot.nodes)
    val (nextIds, afterIds) = numbered(keyed.map(_._1))
    val start               = (Map.empty[Key, DocumentRuns], Vector.empty[(TreeNodeId, TreeNode)], afterIds)
    val (nextDocuments, changedRuns, nextUnused) = documentsIn(keyed).foldLeft(start) {
      case ((built, changed, unused), (key, document)) =>
        val step = DocumentRuns.next(document, documents.get(key), frame, unused)
        (built.updated(key, step.runs), changed ++ step.changed, step.unused)
    }
    val children = keyed.map(_._1).groupMap(key => surfaceOf(key).filter(nextIds.contains))(nextIds)
    val described = keyed.map { (key, node) =>
      val controls = children.getOrElse(Some(key), Vector.empty)
      nextIds(key) -> nodeFor(node, controls, nextDocuments.get(key), frame.cellMetrics)
    }
    val window    = WindowId -> TreeNode(TreeRole.Window, WindowName, children = children.getOrElse(None, Vector.empty))
    val nextNodes = window +: described
    val changed   = nextNodes.filterNot((id, node) => nodes.get(id).contains(node)) ++ changedRuns
    val nextFocus = keyed.reverseIterator.collectFirst { case (key, node) if node.focused => nextIds(key) }
    val focused   = nextFocus.getOrElse(WindowId)
    Step(ScreenReaderTree(nextIds, nextDocuments, nextNodes.toMap, focused, nextUnused), TreeUpdate(changed, focused))

  private def documentsIn(keyed: Vector[(Key, AccessibleNode)]): Vector[(Key, AccessibleValue.DocumentText)] =
    keyed.flatMap((key, node) => node.value.collect { case text: AccessibleValue.DocumentText => key -> text })

  private def numbered(keys: Vector[Key]): (Map[Key, TreeNodeId], TreeNodeId) =
    keys.foldLeft((Map.empty[Key, TreeNodeId], unused)) {
      case ((numbers, free), key) =>
        ids.get(key) match
          case Some(id) => (numbers.updated(key, id), free)
          case None     => (numbers.updated(key, free), free.next)
    }

object ScreenReaderTree:

  final case class Step(tree: ScreenReaderTree, update: TreeUpdate)

  val WindowId: TreeNodeId = TreeNodeId(0)

  private val WindowName = "Serenity"

  val empty: ScreenReaderTree = ScreenReaderTree(Map.empty, Map.empty, Map.empty, WindowId, WindowId.next)

  /** A snapshot id and which of the nodes sharing it this is: two headings of one dialog have the same id. */
  final private[tree] case class Key(id: String, occurrence: Int)

  private def withKeys(nodes: List[AccessibleNode]): Vector[(Key, AccessibleNode)] =
    nodes
      .foldLeft((Vector.empty[(Key, AccessibleNode)], Map.empty[String, Int])) {
        case ((keyed, seen), node) =>
          val occurrence = seen.getOrElse(node.id, 0)
          (keyed :+ (Key(node.id, occurrence) -> node), seen.updated(node.id, occurrence + 1))
      }
      ._1

  /** A control's id is its surface's, a slash and its own, which may hold slashes too. */
  private def surfaceOf(key: Key): Option[Key] =
    Option(key.id.indexOf('/')).filter(_ > 0).map(slash => Key(key.id.take(slash), 0))

  private def nodeFor(
    node: AccessibleNode,
    controls: Vector[TreeNodeId],
    document: Option[DocumentRuns],
    metrics: CellMetrics
  ): TreeNode =
    val spoken = node.value.filter(_ => document.isEmpty).map(_.text)
    val status = node.role == AccessibilityRole.Status
    TreeNode(
      roleOf(node.role),
      if status then spoken.getOrElse(node.name) else node.name,
      if status then None else spoken,
      node.selected,
      Some(
        PixelRect(
          metrics.toPixelX(node.bounds.x),
          metrics.toPixelY(node.bounds.y),
          metrics.toPixelX(node.bounds.width),
          metrics.toPixelY(node.bounds.height)
        )
      ),
      document.fold(controls)(runs => if controls.isEmpty then runs.ids else controls ++ runs.ids),
      document.flatMap(_.selection)
    )

  private def roleOf(role: AccessibilityRole): TreeRole =
    role match
      case AccessibilityRole.Document  => TreeRole.Document
      case AccessibilityRole.Dialog    => TreeRole.Dialog
      case AccessibilityRole.Panel     => TreeRole.Panel
      case AccessibilityRole.Button    => TreeRole.Button
      case AccessibilityRole.TextField => TreeRole.TextField
      case AccessibilityRole.Status    => TreeRole.Status
      case AccessibilityRole.Heading   => TreeRole.Heading
