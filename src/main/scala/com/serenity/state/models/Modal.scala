package com.serenity.state.models

import com.serenity.io.{DocumentFormat, FileType, SaveFormat}
import com.serenity.richtext.{FidelityReport, SaveTarget}
import com.serenity.session.SessionId
import com.serenity.text.TextEditing
import com.serenity.ui.widget.TextField

final case class FileWorkflowSuggestion(
    value: String,
    isDirectory: Boolean = false
)

enum FileWorkflowMode:
  case Open
  case OpenFolder
  case SaveAs

enum FileWorkflowField:
  case Filename
  case Format
  case Path

enum ReplaceWorkflowField:
  case Find
  case ReplaceWith

enum ReplaceWorkflowAction:
  case ReplaceNext
  case ReplaceAll

enum ReplaceWorkflowScope:
  case CurrentBuffer
  case Selection

  def resolve(
    selection: Option[Selection],
    offsetFor: CursorPosition => Int
  ): Either[ReplaceScopeError, ReplaceScopeRange] =
    this match
      case ReplaceWorkflowScope.CurrentBuffer => Right(ReplaceScopeRange.WholeBuffer)
      case ReplaceWorkflowScope.Selection =>
        selection
          .toRight(ReplaceScopeError.MissingSelection)
          .map(selected => ReplaceScopeRange.Selection(offsetFor(selected.start), offsetFor(selected.end)))

enum ReplaceScopeRange:
  case WholeBuffer
  case Selection(startOffset: Int, endOffset: Int)

enum ReplaceScopeError:
  case MissingSelection

  def message: String =
    this match
      case MissingSelection => "Select text to limit replacement"

enum CloseScope:
  case Current
  case All
  case Others
  case Quit
  // #6: like Quit for the save/discard prompts, but no buffer is dropped -- the whole session is snapshotted and the
  // editor is replaced by the start page, so [Tab] Quick-resume restores everything exactly as it was left.
  case ReturnToStartPage
  // #2021: Quit that starts again once the session is saved; cancelling the prompts cancels the restart.
  case Restart(mode: RestartMode)
  // #1673: one tab closed from its close affordance, which need not be the active one. The workflow only ever closes
  // the active buffer (and shows a dirty one while prompting about it), so `returnTo` -- the tab active when the close
  // began -- is made active again once `bufferId` is closed or the prompt is cancelled.
  case Tab(bufferId: BufferId, returnTo: Option[BufferId])

/** The answers to "save changes before closing?". */
enum CloseWorkflowChoice:
  case Save
  case Discard
  case Cancel

/** A close in progress, held on `runtime.actionStack` while it asks about `currentBufferId`: the prompt it shows is a
  * [[ConfirmPrompt.closeUnsaved]] whose answers resolve this state.
  */
final case class CloseWorkflowState(
    scope: CloseScope,
    currentBufferId: BufferId,
    currentBufferLabel: String,
    remainingBufferIds: List[BufferId] = Nil
):
  def prompt: ConfirmPrompt = ConfirmPrompt.closeUnsaved(currentBufferLabel)

final case class ReplaceWorkflowState(
    findText: String = "",
    replacementText: String = "",
    activeField: ReplaceWorkflowField = ReplaceWorkflowField.Find,
    selectedAction: ReplaceWorkflowAction = ReplaceWorkflowAction.ReplaceAll,
    selectedScope: ReplaceWorkflowScope = ReplaceWorkflowScope.CurrentBuffer,
    statusMessage: Option[String] = None
):

  def appendToActiveField(char: Char): ReplaceWorkflowState =
    activeField match
      case ReplaceWorkflowField.Find        => copy(findText = findText + char, statusMessage = None)
      case ReplaceWorkflowField.ReplaceWith => copy(replacementText = replacementText + char, statusMessage = None)

  def deleteFromActiveField: ReplaceWorkflowState =
    activeField match
      case ReplaceWorkflowField.Find => copy(findText = findText.dropRight(1), statusMessage = None)
      case ReplaceWorkflowField.ReplaceWith =>
        copy(replacementText = replacementText.dropRight(1), statusMessage = None)

  def deleteWordBackwardFromActiveField: ReplaceWorkflowState =
    activeField match
      case ReplaceWorkflowField.Find =>
        copy(findText = TextEditing.deleteWordBackward(findText), statusMessage = None)
      case ReplaceWorkflowField.ReplaceWith =>
        copy(replacementText = TextEditing.deleteWordBackward(replacementText), statusMessage = None)

  def deleteForwardFromActiveField: ReplaceWorkflowState =
    this

  def deleteWordForwardFromActiveField: ReplaceWorkflowState =
    activeField match
      case ReplaceWorkflowField.Find =>
        copy(findText = TextEditing.deleteWordForward(findText), statusMessage = None)
      case ReplaceWorkflowField.ReplaceWith =>
        copy(replacementText = TextEditing.deleteWordForward(replacementText), statusMessage = None)

  def switchField(delta: Int): ReplaceWorkflowState =
    val fields       = List(ReplaceWorkflowField.Find, ReplaceWorkflowField.ReplaceWith)
    val currentIndex = fields.indexOf(activeField)
    val rawIndex     = (currentIndex + delta) % fields.length
    val wrappedIndex = if rawIndex < 0 then fields.length + rawIndex else rawIndex
    copy(activeField = fields(wrappedIndex), statusMessage = None)

  def moveAction(delta: Int): ReplaceWorkflowState =
    val actions      = List(ReplaceWorkflowAction.ReplaceNext, ReplaceWorkflowAction.ReplaceAll)
    val currentIndex = actions.indexOf(selectedAction)
    val rawIndex     = (currentIndex + delta) % actions.length
    val wrappedIndex = if rawIndex < 0 then actions.length + rawIndex else rawIndex
    copy(selectedAction = actions(wrappedIndex), statusMessage = None)

  def moveScope(delta: Int): ReplaceWorkflowState =
    val scopes       = List(ReplaceWorkflowScope.CurrentBuffer, ReplaceWorkflowScope.Selection)
    val currentIndex = scopes.indexOf(selectedScope)
    val rawIndex     = (currentIndex + delta) % scopes.length
    val wrappedIndex = if rawIndex < 0 then scopes.length + rawIndex else rawIndex
    copy(selectedScope = scopes(wrappedIndex), statusMessage = None)

sealed trait FileWorkflowState:

  /** Derived from the concrete subtype rather than stored, so it can never disagree with which subtype this is. */
  def mode: FileWorkflowMode = this match
    case _: OpenFileWorkflowState       => FileWorkflowMode.Open
    case _: OpenFolderFileWorkflowState => FileWorkflowMode.OpenFolder
    case _: SaveAsFileWorkflowState     => FileWorkflowMode.SaveAs

  /** Whether the folder this form shows can be taken as the project root: both ways of opening, not Save As. */
  def canOpenAsProjectRoot: Boolean = mode != FileWorkflowMode.SaveAs

  def filename: String
  def path: String
  def activeField: FileWorkflowField
  def suggestions: List[FileWorkflowSuggestion]
  def selectedSuggestionIndex: Int
  def missingPathSegments: List[String]
  def confirmCreateDirectories: Boolean
  def statusMessage: Option[String]

  /** Whether the buffer this workflow was opened for currently carries rich formatting (marks, alignment, paragraph
    * roles) -- captured once when the workflow modal opens (`openFileWorkflowModal`), not re-derived live, since the
    * buffer being saved cannot change out from under an open save dialog. `false` for `Open` (nothing is being saved)
    * and for a brand-new/never-imported buffer.
    */
  def bufferHasRichFormatting: Boolean

  /** What saving the buffer as each format would do with each feature of a rich document, captured with
    * [[bufferHasRichFormatting]] when the workflow opens.
    */
  def saveReports: Map[SaveTarget, FidelityReport]

  /** One line on what saving at the currently-typed extension keeps read-only, converts, drops or removes (for example
    * "1 table preserved read-only"), when that is anything.
    */
  def fidelityNote: Option[String] =
    saveReports.get(FileType.saveTarget(detectedFileType)).map(_.summary).filter(_.nonEmpty)

  /** The format the currently-typed `filename` would save as, detected from its extension exactly like a completed save
    * would (`FileType.fromExtension`). A filename with no extension -- notably a brand-new buffer's first Save As,
    * which has no existing extension to inherit -- defaults to [[FileType.Text]] rather than `Unknown`, per issue
    * #1253: a sensible default display rather than new persisted per-buffer state.
    */
  def detectedFileType: FileType =
    val trimmed = filename.trim
    trimmed.lastIndexOf('.') match
      case dotIndex if dotIndex > 0 && dotIndex < trimmed.length - 1 =>
        FileType.fromExtension(trimmed.substring(dotIndex + 1))
      case _ =>
        FileType.Text

  /** True when saving at the currently-typed extension would discard this buffer's rich formatting -- the proactive
    * counterpart to the reactive `LossyRichTextOverwriteException` catch in `saveBufferEffect` (issue #1253).
    */
  def wouldLoseFormatting: Boolean =
    DocumentFormat.wouldLoseFormatting(bufferHasRichFormatting, detectedFileType)

  protected def rebuild(
    filename: String,
    path: String,
    activeField: FileWorkflowField,
    suggestions: List[FileWorkflowSuggestion],
    selectedSuggestionIndex: Int,
    missingPathSegments: List[String],
    confirmCreateDirectories: Boolean,
    statusMessage: Option[String]
  ): FileWorkflowState

  def operationLabel: String
  def supportsFilenameSuggestions: Boolean

  def updated(
    filename: String = filename,
    path: String = path,
    activeField: FileWorkflowField = activeField,
    suggestions: List[FileWorkflowSuggestion] = suggestions,
    selectedSuggestionIndex: Int = selectedSuggestionIndex,
    missingPathSegments: List[String] = missingPathSegments,
    confirmCreateDirectories: Boolean = confirmCreateDirectories,
    statusMessage: Option[String] = statusMessage
  ): FileWorkflowState =
    rebuild(
      filename = filename,
      path = path,
      activeField = activeField,
      suggestions = suggestions,
      selectedSuggestionIndex = selectedSuggestionIndex,
      missingPathSegments = missingPathSegments,
      confirmCreateDirectories = confirmCreateDirectories,
      statusMessage = statusMessage
    )

  def appendToActiveField(char: Char): FileWorkflowState =
    activeField match
      case FileWorkflowField.Filename => updated(filename = filename + char, statusMessage = None)
      case FileWorkflowField.Path     => updated(path = path + char, statusMessage = None)
      case FileWorkflowField.Format   => this

  def deleteFromActiveField: FileWorkflowState =
    activeField match
      case FileWorkflowField.Filename => updated(filename = filename.dropRight(1), statusMessage = None)
      case FileWorkflowField.Path     => updated(path = path.dropRight(1), statusMessage = None)
      case FileWorkflowField.Format   => this

  def deleteWordBackwardFromActiveField: FileWorkflowState =
    activeField match
      case FileWorkflowField.Filename =>
        updated(filename = TextEditing.deleteWordBackward(filename), statusMessage = None)
      case FileWorkflowField.Path =>
        updated(path = TextEditing.deleteWordBackward(path), statusMessage = None)
      case FileWorkflowField.Format =>
        this

  def deleteForwardFromActiveField: FileWorkflowState =
    this

  def deleteWordForwardFromActiveField: FileWorkflowState =
    activeField match
      case FileWorkflowField.Filename =>
        updated(filename = TextEditing.deleteWordForward(filename), statusMessage = None)
      case FileWorkflowField.Path =>
        updated(path = TextEditing.deleteWordForward(path), statusMessage = None)
      case FileWorkflowField.Format =>
        this

  /** The fields Tab/Shift-Tab cycle through -- `Format` is only reachable here for `SaveAsFileWorkflowState` (Open has
    * no format concept, and `Open`'s dialog never surfaces a format field to Tab into).
    */
  def cyclableFields: List[FileWorkflowField] = List(FileWorkflowField.Filename, FileWorkflowField.Path)

  def switchField(delta: Int): FileWorkflowState =
    val fields       = cyclableFields
    val currentIndex = fields.indexOf(activeField)
    val rawIndex     = (currentIndex + delta) % fields.length
    val wrappedIndex = if rawIndex < 0 then fields.length + rawIndex else rawIndex
    updated(activeField = fields(wrappedIndex), statusMessage = None)

  def moveSuggestion(delta: Int): FileWorkflowState =
    if suggestions.isEmpty then this
    else
      val rawIndex     = (selectedSuggestionIndex + delta) % suggestions.length
      val wrappedIndex = if rawIndex < 0 then suggestions.length + rawIndex else rawIndex
      updated(selectedSuggestionIndex = wrappedIndex, statusMessage = None)

  /** True when accepting the currently-selected suggestion should open a file rather than descend into a directory: the
    * open dialog's Path field pointed at a file suggestion (#1289). Directories and save-as always keep browsing.
    */
  def acceptedSuggestionOpensFile: Boolean =
    mode == FileWorkflowMode.Open &&
      activeField == FileWorkflowField.Path &&
      suggestions.lift(selectedSuggestionIndex).exists(!_.isDirectory)

  def applySelectedSuggestion: FileWorkflowState =
    suggestions.lift(selectedSuggestionIndex) match
      case Some(suggestion) =>
        val separator = java.io.File.separator
        val normalizedValue =
          if suggestion.isDirectory && !suggestion.value.endsWith(separator) then suggestion.value + separator
          else suggestion.value
        activeField match
          case FileWorkflowField.Path =>
            updated(path = normalizedValue, statusMessage = None)
          case FileWorkflowField.Filename =>
            updated(filename = normalizedValue, statusMessage = None)
          case FileWorkflowField.Format =>
            this
      case None => this

final case class OpenFileWorkflowState(
    filename: String = "",
    path: String = "",
    activeField: FileWorkflowField = FileWorkflowField.Path,
    suggestions: List[FileWorkflowSuggestion] = Nil,
    selectedSuggestionIndex: Int = 0,
    missingPathSegments: List[String] = Nil,
    confirmCreateDirectories: Boolean = false,
    statusMessage: Option[String] = None,
    bufferHasRichFormatting: Boolean = false,
    saveReports: Map[SaveTarget, FidelityReport] = Map.empty
) extends FileWorkflowState:
  val operationLabel: String               = "Open"
  val supportsFilenameSuggestions: Boolean = true

  // The open dialog is a directory browser: Tab/Shift-Tab stay on the Path field rather than cycling into a filename
  // input, so the whole flow is "type/navigate a path, pick from the listing" (#1289).
  override def cyclableFields: List[FileWorkflowField] = List(FileWorkflowField.Path)

  protected def rebuild(
    filename: String,
    path: String,
    activeField: FileWorkflowField,
    suggestions: List[FileWorkflowSuggestion],
    selectedSuggestionIndex: Int,
    missingPathSegments: List[String],
    confirmCreateDirectories: Boolean,
    statusMessage: Option[String]
  ): FileWorkflowState =
    copy(
      filename = filename,
      path = path,
      activeField = activeField,
      suggestions = suggestions,
      selectedSuggestionIndex = selectedSuggestionIndex,
      missingPathSegments = missingPathSegments,
      confirmCreateDirectories = confirmCreateDirectories,
      statusMessage = statusMessage
    )

final case class OpenFolderFileWorkflowState(
    filename: String = "",
    path: String = "",
    activeField: FileWorkflowField = FileWorkflowField.Path,
    suggestions: List[FileWorkflowSuggestion] = Nil,
    selectedSuggestionIndex: Int = 0,
    missingPathSegments: List[String] = Nil,
    confirmCreateDirectories: Boolean = false,
    statusMessage: Option[String] = None,
    bufferHasRichFormatting: Boolean = false,
    saveReports: Map[SaveTarget, FidelityReport] = Map.empty
) extends FileWorkflowState:
  val operationLabel: String               = "Open Folder"
  val supportsFilenameSuggestions: Boolean = false

  // A folder has no filename to type: the form is the Path field and the directories listed under it.
  override def cyclableFields: List[FileWorkflowField] = List(FileWorkflowField.Path)

  protected def rebuild(
    filename: String,
    path: String,
    activeField: FileWorkflowField,
    suggestions: List[FileWorkflowSuggestion],
    selectedSuggestionIndex: Int,
    missingPathSegments: List[String],
    confirmCreateDirectories: Boolean,
    statusMessage: Option[String]
  ): FileWorkflowState =
    copy(
      filename = filename,
      path = path,
      activeField = activeField,
      suggestions = suggestions,
      selectedSuggestionIndex = selectedSuggestionIndex,
      missingPathSegments = missingPathSegments,
      confirmCreateDirectories = confirmCreateDirectories,
      statusMessage = statusMessage
    )

final case class SaveAsFileWorkflowState(
    filename: String = "",
    path: String = "",
    activeField: FileWorkflowField = FileWorkflowField.Filename,
    suggestions: List[FileWorkflowSuggestion] = Nil,
    selectedSuggestionIndex: Int = 0,
    missingPathSegments: List[String] = Nil,
    confirmCreateDirectories: Boolean = false,
    statusMessage: Option[String] = None,
    bufferHasRichFormatting: Boolean = false,
    saveReports: Map[SaveTarget, FidelityReport] = Map.empty
) extends FileWorkflowState:
  val operationLabel: String               = "Save As"
  val supportsFilenameSuggestions: Boolean = false

  override def cyclableFields: List[FileWorkflowField] =
    List(FileWorkflowField.Filename, FileWorkflowField.Format, FileWorkflowField.Path)

  protected def rebuild(
    filename: String,
    path: String,
    activeField: FileWorkflowField,
    suggestions: List[FileWorkflowSuggestion],
    selectedSuggestionIndex: Int,
    missingPathSegments: List[String],
    confirmCreateDirectories: Boolean,
    statusMessage: Option[String]
  ): FileWorkflowState =
    copy(
      filename = filename,
      path = path,
      activeField = activeField,
      suggestions = suggestions,
      selectedSuggestionIndex = selectedSuggestionIndex,
      missingPathSegments = missingPathSegments,
      confirmCreateDirectories = confirmCreateDirectories,
      statusMessage = statusMessage
    )

  /** Steps `filename`'s extension through `SaveFormat.ordered` by `delta` (with wraparound), starting from the format
    * `detectedFileType` currently resolves to. Rewrites the extension in place -- replacing an existing one, or
    * appending the new one if `filename` has none -- while preserving everything before it exactly.
    */
  def cycleFormat(delta: Int): SaveAsFileWorkflowState =
    val formats      = SaveFormat.ordered
    val currentIndex = formats.indexOf(SaveFormat.fromFileType(detectedFileType))
    val rawIndex     = (currentIndex + delta) % formats.length
    val wrappedIndex = if rawIndex < 0 then formats.length + rawIndex else rawIndex
    val nextFormat   = formats(wrappedIndex)
    val dotIndex     = filename.lastIndexOf('.')
    val baseName     = if dotIndex > 0 then filename.substring(0, dotIndex) else filename
    copy(filename = baseName + nextFormat.canonicalExtension, statusMessage = None)

object FileWorkflowState:

  def apply(
    mode: FileWorkflowMode,
    filename: String = "",
    path: String = "",
    activeField: FileWorkflowField = FileWorkflowField.Filename,
    suggestions: List[FileWorkflowSuggestion] = Nil,
    selectedSuggestionIndex: Int = 0,
    missingPathSegments: List[String] = Nil,
    confirmCreateDirectories: Boolean = false,
    statusMessage: Option[String] = None,
    bufferHasRichFormatting: Boolean = false,
    saveReports: Map[SaveTarget, FidelityReport] = Map.empty
  ): FileWorkflowState =
    mode match
      case FileWorkflowMode.Open =>
        OpenFileWorkflowState(
          filename = filename,
          path = path,
          activeField = activeField,
          suggestions = suggestions,
          selectedSuggestionIndex = selectedSuggestionIndex,
          missingPathSegments = missingPathSegments,
          confirmCreateDirectories = confirmCreateDirectories,
          statusMessage = statusMessage,
          bufferHasRichFormatting = bufferHasRichFormatting,
          saveReports = saveReports
        )
      case FileWorkflowMode.OpenFolder =>
        OpenFolderFileWorkflowState(
          filename = filename,
          path = path,
          activeField = activeField,
          suggestions = suggestions,
          selectedSuggestionIndex = selectedSuggestionIndex,
          missingPathSegments = missingPathSegments,
          confirmCreateDirectories = confirmCreateDirectories,
          statusMessage = statusMessage,
          bufferHasRichFormatting = bufferHasRichFormatting,
          saveReports = saveReports
        )
      case FileWorkflowMode.SaveAs =>
        SaveAsFileWorkflowState(
          filename = filename,
          path = path,
          activeField = activeField,
          suggestions = suggestions,
          selectedSuggestionIndex = selectedSuggestionIndex,
          missingPathSegments = missingPathSegments,
          confirmCreateDirectories = confirmCreateDirectories,
          statusMessage = statusMessage,
          bufferHasRichFormatting = bufferHasRichFormatting,
          saveReports = saveReports
        )

/** What a session-name [[TextPrompt]] is collecting a name for -- naming a brand-new session (issue #1390's
  * `saveSessionAs`) or renaming an existing one (`renameSession`, which needs to know which session).
  */
enum SessionNamePromptMode:
  case SaveAs
  case Rename(sessionId: SessionId)

/** Which session picker to open: picking a session either loads it or asks for its new name (`renameSession` needs both
  * the id and the new name, so renaming is a pick-then-name flow).
  */
enum SessionListPurpose:
  case Open
  case Rename

enum Modal:

  /** A one-field prompt -- go to line, rename symbol, name a session; see [[TextPrompt]]. */
  case TextPrompt(
      prompt: com.serenity.state.models.TextPrompt
  )

  /** A list to pick one entry from -- the session pickers, among others; see [[ListPicker]]. */
  case ListPicker(
      picker: com.serenity.state.models.ListPicker
  )

  /** Which panels show, on which edge and in what order; see [[PanelArrangement]]. */
  case PanelArrangement(
      arrangement: com.serenity.state.models.PanelArrangement
  )

  /** Find in the current buffer: the query being typed, and what it has matched so far. `preview` is the match nearest
    * the caret while the query is still being typed, before `results` hold them all.
    */
  case Find(
      query: TextField,
      results: Vector[FindResult],
      currentIndex: Int,
      options: FindOptions = FindOptions.default,
      capped: Boolean = false,
      preview: Option[FindResult] = None,
      origin: Option[FindOrigin] = None
  )

  case FileWorkflow(
      workflow: FileWorkflowState
  )

  case ReplaceWorkflow(
      workflow: ReplaceWorkflowState
  )

  /** A question with typed answers -- see [[ConfirmPrompt]]. */
  case Confirm(
      prompt: ConfirmPrompt
  )
