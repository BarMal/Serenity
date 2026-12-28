package com.serenity.state.manager

import cats.effect.IO
import com.serenity.lsp.LspEffect
import com.serenity.lsp.config.LanguageId
import com.serenity.state.models.*

/** Setting the focused buffer's language, and moving its language-server binding from the old language to the new. */
final private[manager] class BufferLanguageEffects(
    currentState: IO[AppState],
    commitState: (AppState, AppState) => IO[Unit],
    enqueueLsp: LspEffect => IO[Unit]
):

  def setBufferLanguage(state: AppState, language: Option[LanguageId]): IO[Unit] =
    (state.focusedBufferId, state.focusedBufferId.flatMap(state.persisted.buffers.get)) match
      case (Some(bufferId), Some(buffer)) =>
        val updateLanguage =
          currentState.flatMap(current =>
            commitState(
              current.copy(persisted =
                current.persisted.copy(buffers =
                  current.persisted.buffers.updatedWith(bufferId)(
                    _.map(live => live.copy(document = live.document.copy(language = language)))
                  )
                )
              ),
              current
            )
          )

        val refreshLspBinding =
          buffer.document.filePath match
            case Some(path) if buffer.document.language != language =>
              val uri    = path.toUri.toString
              val text   = buffer.document.content
              val served = state.persisted.config.largeFiles.allowsLanguageTooling(buffer.document)
              val closeOld =
                buffer.document.language
                  .filter(_ => served)
                  .fold(IO.unit)(previous => enqueueLsp(LspEffect.FileClosed(uri, previous)))
              val openNew =
                if !state.editingContext.hasCodeTooling || !served then IO.unit
                else language.fold(IO.unit)(next => enqueueLsp(LspEffect.FileOpened(uri, next, text)))
              closeOld >> openNew
            case _ =>
              IO.unit

        updateLanguage >> refreshLspBinding
      case _ =>
        IO.unit
