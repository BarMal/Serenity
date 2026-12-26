package com.serenity.ui.accessibility.tree

import com.serenity.ui.layout.PixelRect

/** The number a native screen-reader library knows a node by. */
opaque type TreeNodeId = Long

object TreeNodeId:
  def apply(number: Long): TreeNodeId = number

  extension (id: TreeNodeId)
    def number: Long     = id
    def next: TreeNodeId = id + 1

  given Ordering[TreeNodeId] = Ordering.Long

enum TreeRole:
  case Window, Document, Dialog, Panel, Button, TextField, Status, Heading, TextRun

/** A place between characters: before the `character`th one of a run, or after its last. */
final case class TextStop(run: TreeNodeId, character: Int)

final case class TreeSelection(anchor: TextStop, focus: TextStop)

/** Where each character of a painted run starts, from the run's left edge, and how wide it is. */
final case class CharacterSpans(positionsPx: Vector[Int], widthsPx: Vector[Int])

/** A stretch of a document on one line. Lengths are in UTF-8 bytes and word starts in characters, each small enough for
  * the one byte AccessKit stores it in.
  */
final case class TextRun(
    text: String,
    characterLengths: Vector[Int],
    wordStarts: Vector[Int],
    spans: Option[CharacterSpans],
    previousOnLine: Option[TreeNodeId],
    nextOnLine: Option[TreeNodeId]
)

final case class TreeNode(
    role: TreeRole,
    name: String = "",
    value: Option[String] = None,
    selected: Boolean = false,
    bounds: Option[PixelRect] = None,
    children: Vector[TreeNodeId] = Vector.empty,
    selection: Option[TreeSelection] = None,
    run: Option[TextRun] = None
)

/** The nodes that are new or different, each in full, and where the focus is. A node is removed by the update that
  * leaves it out of its parent's children.
  */
final case class TreeUpdate(nodes: Vector[(TreeNodeId, TreeNode)], focus: TreeNodeId)
