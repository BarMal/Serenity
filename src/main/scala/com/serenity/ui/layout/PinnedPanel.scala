package com.serenity.ui.layout

import java.nio.file.Path

import com.serenity.state.models.{BufferId, OutlineScope, SurfaceContent, SurfaceId}
import com.serenity.ui.widget.{EndBehaviour, ListScroll, SelectableList, TreeChildren, TreeNode, TreeRow, TreeView}

enum PanelPosition:
  case Left, Right, Bottom, Top

/** Identifies which pinned panel a panel operation addresses -- either a specific surface, or "whichever panel is
  * pinned at this position" (see `PanelStateReducer`'s per-operation resolution for what "whichever" means there).
  */
enum PanelTarget:
  case ById(surfaceId: SurfaceId)
  case ByPosition(position: PanelPosition)

final case class PinnedPanel(
    position: PanelPosition,
    content: PanelContent,
    size: Int
)

/** The [[SurfaceContent]] cases that can be pinned to a panel position. `SurfaceContent` is the single authoritative
  * content model; each case here wraps the exact `SurfaceContent` value it stands for, so a panel and its underlying
  * surface can never carry different payloads for the same content -- there is no second enum to keep in sync by hand
  * (issue #1009).
  */
enum PanelContent(val asSurfaceContent: SurfaceContent):
  case DirectoryTree(tree: DirectoryTreeData, selectedPath: Option[Path] = None, scroll: ListScroll = ListScroll())
      extends PanelContent(SurfaceContent.DirectoryTree(tree, selectedPath, scroll))
  case Terminal(buffer: String, cursor: Int) extends PanelContent(SurfaceContent.Terminal(buffer, cursor))

  case Outline(
      symbols: List[Symbol],
      activeLocation: Option[Location] = None,
      scope: OutlineScope = OutlineScope.Document
  ) extends PanelContent(SurfaceContent.Outline(symbols, activeLocation, scope = scope))

  case Comments(symbols: List[Symbol], activeLocation: Option[Location] = None)
      extends PanelContent(SurfaceContent.Comments(symbols, activeLocation))
  case Diagnostics(issues: List[Diagnostic], activeLocation: Option[Location] = None)
      extends PanelContent(SurfaceContent.Diagnostics(issues, activeLocation))
  case MarkdownPreview(bufferId: BufferId, title: String)
      extends PanelContent(SurfaceContent.MarkdownPreview(bufferId, title))

object PanelContent:

  /** The pinnable subset of `SurfaceContent` -- `None` for any case that is not a panel content kind. */
  def fromSurfaceContent(content: SurfaceContent): Option[PanelContent] =
    content match
      case SurfaceContent.DirectoryTree(tree, selectedPath, scroll) =>
        Some(DirectoryTree(tree, selectedPath, scroll))
      case SurfaceContent.Terminal(buffer, cursor)                   => Some(Terminal(buffer, cursor))
      case SurfaceContent.Outline(symbols, activeLocation, _, scope) => Some(Outline(symbols, activeLocation, scope))
      case SurfaceContent.Comments(symbols, activeLocation, _)       => Some(Comments(symbols, activeLocation))
      case SurfaceContent.Diagnostics(issues, activeLocation, _)     => Some(Diagnostics(issues, activeLocation))
      case SurfaceContent.MarkdownPreview(bufferId, title)           => Some(MarkdownPreview(bufferId, title))
      case _                                                         => None

/** `loading`, `stale` and `failed` track each shown directory's listing: a directory is listed when it is shown (the
  * root, or expanded) and has no listing yet or a stale one, unless a listing is already on its way or last failed.
  */
final case class DirectoryTreeData(
    rootPath: Path,
    expandedPaths: Set[Path] = Set.empty,
    entries: Map[Path, List[DirEntry]] = Map.empty,
    loading: Set[Path] = Set.empty,
    stale: Set[Path] = Set.empty,
    failed: Map[Path, String] = Map.empty,
    rootCollapsed: Boolean = false
):

  /** The folders shown open: the expanded ones, and the root unless it was folded away. */
  def shownExpanded: Set[Path] =
    if rootCollapsed then expandedPaths - rootPath else expandedPaths + rootPath

  /** Built and flattened once per tree value. Moving the selection or repainting reuses the same tree, so only what
    * makes a new one -- expanding, collapsing or a new listing -- pays for flattening again.
    */
  private lazy val nodes: Vector[TreeNode[Path, DirectoryTreeNode]] =
    Vector(DirectoryTreeData.node(this, rootPath, DirectoryTreeData.nameOf(rootPath), isDirectory = true))
  private lazy val treeRows: Vector[TreeRow[Path, DirectoryTreeNode]] =
    TreeView.flatten(nodes, shownExpanded)
  private lazy val flattenedRows: Vector[DirectoryTreeRow] = treeRows.map(DirectoryTreeData.rowOf(this, _))

  def awaitingListing: Set[Path] =
    shownExpanded.filter(path =>
      (!entries.contains(path) || stale.contains(path)) && !loading.contains(path) && !failed.contains(path)
    )

  def listingRequested(paths: Set[Path]): DirectoryTreeData =
    copy(loading = loading ++ paths)

  def listed(path: Path, listing: List[DirEntry]): DirectoryTreeData =
    copy(
      entries = entries.updated(path, listing),
      loading = loading - path,
      stale = stale - path,
      failed = failed - path
    )

  def listingFailed(path: Path, reason: String): DirectoryTreeData =
    copy(loading = loading - path, failed = failed.updated(path, reason))

  /** Clears `path`'s failure so it is listed again the next time it is shown. */
  def retried(path: Path): DirectoryTreeData =
    copy(failed = failed - path)

final case class DirectoryTreeRow(
    path: Path,
    name: String,
    isDirectory: Boolean,
    depth: Int,
    isRoot: Boolean,
    isExpanded: Boolean,
    isLoaded: Boolean,
    isLoading: Boolean = false,
    failure: Option[String] = None
)

/** What the explorer's [[TreeView]] carries for each file or folder besides its path. */
final case class DirectoryTreeNode(
    path: Path,
    name: String,
    isDirectory: Boolean,
    isLoading: Boolean,
    failure: Option[String]
)

object DirectoryTreeData:

  def visibleRows(tree: DirectoryTreeData): Vector[DirectoryTreeRow] = tree.flattenedRows

  /** The visible rows as a list selecting `selectedPath`'s row, scrolled to where `scroll` shows them in `viewportRows`
    * -- the one place the explorer's keys, wheel, painting and hit-testing get their window from.
    */
  def rowList(
    tree: DirectoryTreeData,
    selectedPath: Option[Path],
    scroll: ListScroll,
    viewportRows: Int
  ): SelectableList[DirectoryTreeRow] =
    val rows     = visibleRows(tree)
    val selected = selectedPath.map(path => rows.indexWhere(_.path == path)).filter(_ >= 0)
    SelectableList(
      rows,
      selected,
      offset = scroll.shownOffset(rows.size, selected, viewportRows),
      endBehaviour = EndBehaviour.Stop
    )

  /** The explorer as a [[TreeView]] selecting `selectedPath`'s row, scrolled to where `scroll` shows them in
    * `viewportRows`: the widget that gives the explorer its Left/Right/Enter semantics.
    */
  def treeView(
    tree: DirectoryTreeData,
    selectedPath: Option[Path],
    scroll: ListScroll,
    viewportRows: Int
  ): TreeView[Path, DirectoryTreeNode] =
    val rows     = tree.treeRows
    val selected = selectedPath.map(path => rows.indexWhere(_.node.key == path)).filter(_ >= 0)
    TreeView(
      tree.nodes,
      tree.shownExpanded,
      SelectableList(
        rows,
        selected,
        offset = scroll.shownOffset(rows.size, selected, viewportRows),
        endBehaviour = EndBehaviour.Stop
      )
    )

  def visibleEntries(tree: DirectoryTreeData): List[(DirEntry, Int)] =
    visibleRows(tree)
      .filterNot(_.isRoot)
      .map(row => DirEntry(row.path, row.name, row.isDirectory) -> (row.depth - 1))
      .toList

  private def nameOf(path: Path): String = path.getFileName.toString

  private def node(
    tree: DirectoryTreeData,
    path: Path,
    name: String,
    isDirectory: Boolean
  ): TreeNode[Path, DirectoryTreeNode] =
    TreeNode(
      path,
      DirectoryTreeNode(path, name, isDirectory, tree.loading.contains(path), tree.failed.get(path)),
      childrenOf(tree, path, isDirectory)
    )

  private def childrenOf(
    tree: DirectoryTreeData,
    directory: Path,
    isDirectory: Boolean
  ): TreeChildren[Path, DirectoryTreeNode] =
    if !isDirectory then TreeChildren.Leaf
    else
      tree.entries.get(directory) match
        case Some(listing) =>
          TreeChildren.Loaded(listing.toVector.map(entry => node(tree, entry.path, entry.name, entry.isDirectory)))
        case None =>
          tree.failed.get(directory) match
            case Some(reason)                             => TreeChildren.Failed(reason)
            case None if tree.loading.contains(directory) => TreeChildren.Loading
            case None                                     => TreeChildren.Unloaded

  private def rowOf(tree: DirectoryTreeData, row: TreeRow[Path, DirectoryTreeNode]): DirectoryTreeRow =
    val shown = row.node.value
    DirectoryTreeRow(
      path = shown.path,
      name = shown.name,
      isDirectory = shown.isDirectory,
      depth = row.depth,
      isRoot = row.parent.isEmpty,
      isExpanded = row.expanded,
      isLoaded = shown.isDirectory && tree.entries.contains(shown.path),
      isLoading = shown.isLoading,
      failure = shown.failure
    )

final case class DirEntry(
    path: Path,
    name: String,
    isDirectory: Boolean,
    isHidden: Boolean = false
)

/** `level` is a heading's depth (1 for the top), where its source says, and `words` its section's word count; both are
  * none for every other kind.
  */
final case class Symbol(
    name: String,
    kind: SymbolKind,
    location: Location,
    level: Option[Int] = None,
    words: Option[Int] = None
)

enum SymbolKind:
  case Function, Class, Method, Variable, Constant, Heading, Bookmark, Comment, Section, Placeholder

  /** A source of a book-wide outline (#3225): a muted row heading that source's symbols, listed but never picked. */
  case Source

/** A place in a document. `path` names the document where a list spans several, as a book's outline does (#3225); none
  * means the document the list belongs to.
  */
final case class Location(
    line: Int,
    column: Int,
    path: Option[Path] = None
)

final case class Diagnostic(
    message: String,
    severity: DiagnosticSeverity,
    location: Location
)

enum DiagnosticSeverity:
  case Error, Warning, Info, Hint
