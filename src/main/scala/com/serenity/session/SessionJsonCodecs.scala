package com.serenity.session

import com.serenity.config.{AppConfig, BundledProseFontMigration, TextMarginMigration}
import com.serenity.richtext.*
import com.serenity.ui.layout.given
import com.serenity.ui.layout.{SessionDockedPanel, SessionWorkspaceNode}
import io.circe.*
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}

given Encoder[SchemaVersion] = Encoder.encodeInt.contramap(_.value)
given Decoder[SchemaVersion] = Decoder.decodeInt.map(SchemaVersion.apply)

/** The session encoder with the config's encoding left to the caller, so one that remembers it can stand in. */
def sessionStateEncoder(config: Encoder[AppConfig]): Encoder[SessionState] =
  given Encoder[AppConfig] = config
  deriveEncoder

given Encoder[SessionDayTally] = deriveEncoder
given Decoder[SessionDayTally] = deriveDecoder

given Encoder[SessionState] = sessionStateEncoder(summon[Encoder[AppConfig]])

given Encoder[SessionLayout] = deriveEncoder

given Encoder[SessionEditorPane] = deriveEncoder
given Decoder[SessionEditorPane] = deriveDecoder

given Decoder[SessionLayout] = Decoder.instance { cursor =>
  for
    editorPanesRaw           <- cursor.get[List[SessionEditorPane]]("editorPanes")
    activeEditorPaneId       <- cursor.get[Option[Int]]("activeEditorPaneId")
    legacyPaneOrder          <- cursor.getOrElse[List[Int]]("paneOrder")(Nil)
    workspaceTree            <- cursor.getOrElse[Option[SessionWorkspaceNode]]("workspaceTree")(None)
    maximizedWorkspaceNodeId <- cursor.getOrElse[Option[String]]("maximizedWorkspaceNodeId")(None)
    persistedPanels          <- cursor.getOrElse[List[Json]]("dockedPanels")(Nil)
  yield
    // Old session files (schema 1, before #820) ordered editorPanes via a separate `paneOrder` key rather than the
    // array order itself; reorder here so the JSON array order (now the sole order signal, #821) matches what the
    // old field would have produced, without carrying `paneOrder` forward as a model field.
    val orderedByLegacyField =
      if legacyPaneOrder.isEmpty then editorPanesRaw
      else
        val byId      = editorPanesRaw.map(pane => pane.id -> pane).toMap
        val requested = legacyPaneOrder.flatMap(byId.get)
        val missing   = editorPanesRaw.filterNot(pane => legacyPaneOrder.contains(pane.id))
        requested ++ missing
    SessionLayout(
      orderedByLegacyField,
      activeEditorPaneId,
      workspaceTree,
      maximizedWorkspaceNodeId,
      persistedPanels.flatMap(_.as[SessionDockedPanel].toOption)
    )
}

given Encoder[SessionFocus] = deriveEncoder
given Decoder[SessionFocus] = deriveDecoder

given Encoder[SessionOpenings] = deriveEncoder
given Decoder[SessionOpenings] = deriveDecoder

given Encoder[SessionBuffer] = deriveEncoder

given Encoder[SessionCursorPosition] = deriveEncoder
given Decoder[SessionCursorPosition] = deriveDecoder

given Encoder[SessionViewport] = deriveEncoder

given Decoder[SessionViewport] = Decoder.instance { cursor =>
  for
    leftColumn    <- cursor.downField("leftColumn").as[Int]
    topLine       <- cursor.downField("topLine").as[Int]
    visibleCols   <- cursor.downField("visibleColumns").as[Int]
    visibleLines  <- cursor.downField("visibleLines").as[Int]
    topVisualLine <- cursor.downField("topVisualLine").as[Option[Int]]
  yield SessionViewport(leftColumn, topLine, visibleCols, visibleLines, topVisualLine.getOrElse(0))
}

given Encoder[SessionFindResult] = deriveEncoder
given Decoder[SessionFindResult] = deriveDecoder

given Encoder[SessionCommentReply] = deriveEncoder
given Decoder[SessionCommentReply] = deriveDecoder

given Encoder[SessionDocumentComment] = deriveEncoder

given Decoder[SessionDocumentComment] = Decoder.instance { cursor =>
  for
    anchor    <- cursor.get[SessionCursorPosition]("anchor")
    focus     <- cursor.get[SessionCursorPosition]("focus")
    text      <- cursor.get[String]("text")
    id        <- cursor.getOrElse[Option[Int]]("id")(None)
    author    <- cursor.getOrElse[Option[String]]("author")(None)
    createdAt <- cursor.getOrElse[Option[Long]]("createdAt")(None)
    editedAt  <- cursor.getOrElse[Option[Long]]("editedAt")(None)
    replies   <- cursor.getOrElse[List[SessionCommentReply]]("replies")(Nil)
    resolved  <- cursor.getOrElse[Boolean]("resolved")(false)
  yield SessionDocumentComment(anchor, focus, text, id, author, createdAt, editedAt, replies, resolved)
}

given Encoder[SessionNote] = deriveEncoder
given Decoder[SessionNote] = deriveDecoder

given Encoder[SessionPlaceholder] = deriveEncoder
given Decoder[SessionPlaceholder] = deriveDecoder

given Encoder[SessionDarling] = deriveEncoder
given Decoder[SessionDarling] = deriveDecoder

given Encoder[SessionFindState] = deriveEncoder

given Decoder[SessionFindState] = Decoder.instance { cursor =>
  for
    query        <- cursor.downField("query").as[String]
    currentIndex <- cursor.downField("currentIndex").as[Int]
    results      <- cursor.downField("results").as[Option[List[SessionFindResult]]]
    resultLines  <- cursor.downField("resultLines").as[Option[List[Int]]]
  yield SessionFindState(
    query = query,
    results = results.getOrElse(resultLines.getOrElse(Nil).map(line => SessionFindResult(line, 0))),
    currentIndex = currentIndex
  )
}

given Decoder[SessionBuffer] = Decoder.instance { cursor =>
  for
    id               <- cursor.get[Int]("id")
    filePath         <- cursor.get[Option[String]]("filePath")
    isDirty          <- cursor.get[Boolean]("isDirty")
    language         <- cursor.get[Option[String]]("language")
    isNewEmpty       <- cursor.get[Boolean]("isNewEmpty")
    cursors          <- cursor.get[List[SessionCursorPosition]]("cursors")
    viewport         <- cursor.get[SessionViewport]("viewport")
    unsavedContent   <- cursor.getOrElse[Option[String]]("unsavedContent")(None)
    richTextDocument <- cursor.getOrElse[Option[RichTextDocument]]("richTextDocument")(None)
    // A session written before the per-feature report holds the old two-set shape; it is read as no report.
    richTextFidelity = cursor.get[Option[FidelityReport]]("richTextFidelity").toOption.flatten
    findState        <- cursor.getOrElse[Option[SessionFindState]]("findState")(None)
    bookmarks        <- cursor.getOrElse[List[SessionCursorPosition]]("bookmarks")(Nil)
    documentComments <- cursor.getOrElse[List[SessionDocumentComment]]("documentComments")(Nil)
    placeholders     <- cursor.getOrElse[List[SessionPlaceholder]]("placeholders")(Nil)
    darlings         <- cursor.getOrElse[List[SessionDarling]]("darlings")(Nil)
    lineEnding       <- cursor.getOrElse[Option[String]]("lineEnding")(None)
    encoding         <- cursor.getOrElse[Option[String]]("encoding")(None)
    hasBom           <- cursor.getOrElse[Boolean]("hasBom")(false)
    revision         <- cursor.getOrElse[Option[String]]("revision")(None)
    hidden           <- cursor.getOrElse[Boolean]("hidden")(false)
    notes            <- cursor.getOrElse[List[SessionNote]]("notes")(Nil)
    contentRef       <- cursor.getOrElse[Option[String]]("contentRef")(None)
    nextCommentId    <- cursor.getOrElse[Option[Int]]("nextCommentId")(None)
    indentation      <- cursor.getOrElse[Option[String]]("indentation")(None)
    openings         <- cursor.getOrElse[Option[SessionOpenings]]("openings")(None)
  yield SessionBuffer(
    id,
    filePath,
    isDirty,
    language,
    isNewEmpty,
    cursors,
    viewport,
    unsavedContent,
    richTextDocument,
    richTextFidelity,
    findState,
    bookmarks,
    documentComments,
    placeholders,
    darlings,
    lineEnding,
    encoding,
    hasBom,
    revision,
    hidden,
    notes,
    contentRef,
    nextCommentId,
    indentation,
    openings
  )
}

given Decoder[SessionState] = Decoder.instance { cursor =>
  for
    schemaVersion <- cursor.getOrElse[SchemaVersion]("schemaVersion")(SchemaVersion(1))
    _ <- Either.cond(
      schemaVersion <= SessionState.CurrentSchemaVersion,
      (),
      DecodingFailure(
        s"Unsupported session schema version: $schemaVersion (current: ${SessionState.CurrentSchemaVersion})",
        cursor.history
      )
    )
    buffers     <- cursor.get[List[SessionBuffer]]("buffers")
    layout      <- cursor.get[SessionLayout]("layout")
    focus       <- cursor.get[Option[SessionFocus]]("focus")
    bufferOrder <- cursor.get[List[Int]]("bufferOrder")
    stored      <- cursor.get[AppConfig]("config")
    withFont =
      if schemaVersion.value < SessionState.BundledProseFontSchema.value then
        BundledProseFontMigration.toBundledDefault(stored)
      else stored
    config =
      if schemaVersion.value < SessionState.TextMarginSchema.value then TextMarginMigration.toLayoutMargin(withFont)
      else withFont
    themeName         <- cursor.get[String]("themeName")
    recentFiles       <- cursor.getOrElse[List[String]]("recentFiles")(Nil)
    recentFilesByMode <- cursor.getOrElse[Map[String, List[String]]]("recentFilesByMode")(Map.empty)
    recentFolders     <- cursor.getOrElse[List[String]]("recentFolders")(Nil)
    commandUsage      <- cursor.getOrElse[Map[String, Int]]("commandUsage")(Map.empty)
    lockedChrome      <- cursor.getOrElse[List[String]]("lockedChrome")(Nil)
    writingDays       <- cursor.getOrElse[Map[String, Json]]("writingDays")(Map.empty)
  yield SessionState(
    buffers = buffers,
    layout = layout,
    focus = focus,
    bufferOrder = bufferOrder,
    config = config,
    themeName = themeName,
    recentFiles = recentFiles,
    recentFilesByMode = recentFilesByMode,
    recentFolders = recentFolders,
    commandUsage = commandUsage,
    lockedChrome = lockedChrome,
    // A tally that does not read is dropped rather than refusing the session it is part of.
    writingDays = writingDays.flatMap((key, json) => json.as[SessionDayTally].toOption.map(key -> _)),
    schemaVersion = schemaVersion
  )
}
