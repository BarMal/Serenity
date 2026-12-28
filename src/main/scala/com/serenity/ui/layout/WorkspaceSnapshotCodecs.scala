package com.serenity.ui.layout

import java.nio.file.Path

import cats.syntax.all.*
import com.serenity.state.models.OutlineScope
import io.circe.*
import io.circe.generic.semiauto.{deriveDecoder, deriveEncoder}

given Encoder[PanelPosition] = Encoder.encodeString.contramap(_.toString)

given Decoder[PanelPosition] = Decoder.decodeString.emap {
  case "Left"   => Right(PanelPosition.Left)
  case "Right"  => Right(PanelPosition.Right)
  case "Bottom" => Right(PanelPosition.Bottom)
  case "Top"    => Right(PanelPosition.Top)
  case other    => Left(s"Unknown PanelPosition: $other")
}

given Encoder[SymbolKind] = Encoder.encodeString.contramap(_.toString)

given Decoder[SymbolKind] = Decoder.decodeString.emap {
  case "Function"    => Right(SymbolKind.Function)
  case "Class"       => Right(SymbolKind.Class)
  case "Method"      => Right(SymbolKind.Method)
  case "Variable"    => Right(SymbolKind.Variable)
  case "Constant"    => Right(SymbolKind.Constant)
  case "Heading"     => Right(SymbolKind.Heading)
  case "Bookmark"    => Right(SymbolKind.Bookmark)
  case "Section"     => Right(SymbolKind.Section)
  case "Placeholder" => Right(SymbolKind.Placeholder)
  case "Source"      => Right(SymbolKind.Source)
  case other         => Left(s"Unknown SymbolKind: $other")
}

given Encoder[DiagnosticSeverity] = Encoder.encodeString.contramap(_.toString)

given Decoder[DiagnosticSeverity] = Decoder.decodeString.emap {
  case "Error"   => Right(DiagnosticSeverity.Error)
  case "Warning" => Right(DiagnosticSeverity.Warning)
  case "Info"    => Right(DiagnosticSeverity.Info)
  case "Hint"    => Right(DiagnosticSeverity.Hint)
  case other     => Left(s"Unknown DiagnosticSeverity: $other")
}

private given Encoder[Path] = Encoder.encodeString.contramap(_.toString)
private given Decoder[Path] =
  Decoder.decodeString.emap(text => Either.catchNonFatal(Path.of(text)).leftMap(_.getMessage))

given Encoder[Location] = deriveEncoder
given Decoder[Location] = deriveDecoder

given Encoder[Symbol] = deriveEncoder
given Decoder[Symbol] = deriveDecoder

given Encoder[Diagnostic] = deriveEncoder
given Decoder[Diagnostic] = deriveDecoder

/** Snapshots written before the root could collapse carry no `rootCollapsed`; derived decoders ignore defaults. */
given Decoder[SessionPanelContent.DirectoryTree] = Decoder.instance { cursor =>
  for
    rootPath      <- cursor.get[String]("rootPath")
    selectedPath  <- cursor.get[Option[String]]("selectedPath")
    expandedPaths <- cursor.get[List[String]]("expandedPaths")
    rootCollapsed <- cursor.getOrElse[Boolean]("rootCollapsed")(false)
  yield SessionPanelContent.DirectoryTree(rootPath, selectedPath, expandedPaths, rootCollapsed)
}

given Encoder[OutlineScope] = Encoder.encodeString.contramap(_.toString)

given Decoder[OutlineScope] = Decoder.decodeString.emap(name =>
  OutlineScope.values.find(_.toString == name).toRight(s"Unknown OutlineScope: $name")
)

/** Outlines saved before they had a scope carry none, and list the document. */
given Decoder[SessionPanelContent.Outline] = Decoder.instance { cursor =>
  for
    symbols <- cursor.get[List[Symbol]]("symbols")
    scope   <- cursor.getOrElse[OutlineScope]("scope")(OutlineScope.Document)
  yield SessionPanelContent.Outline(symbols, scope)
}

given Encoder[SessionPanelContent] = deriveEncoder
given Decoder[SessionPanelContent] = deriveDecoder

given Encoder[SessionPinnedPanel] = deriveEncoder
given Decoder[SessionPinnedPanel] = deriveDecoder

given Encoder[SessionWorkspaceNode] = deriveEncoder
given Decoder[SessionWorkspaceNode] = deriveDecoder

given Encoder[SessionDockedPanel] = deriveEncoder
given Decoder[SessionDockedPanel] = deriveDecoder
