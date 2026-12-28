package com.serenity.state.manager

import com.serenity.document.{DocumentNavigation, DocumentOutline, SectionWordCounts}
import com.serenity.state.models.*
import com.serenity.ui.layout.Symbol

/** Pure symbol-list lookups shared by panel population (outline/comments panels), UI preset restoration, and symbol
  * navigation -- kept dependency-free so none of those concerns need an IO port just to read them.
  */
private[manager] object PanelSymbolLookup:

  def outlineSymbols(state: AppState): List[Symbol] =
    state.activeBuffer.map(outlineSymbolsForBuffer).getOrElse(Nil)

  /** What the outline shows of `buffer`: [[outlineSymbolsForBuffer]] with each heading's section word count. */
  def countedOutlineSymbols(state: AppState, buffer: Buffer): List[Symbol] =
    SectionWordCounts.attach(buffer.document.content, outlineSymbolsForBuffer(buffer), state.runtime.sectionWords)

  def outlineSymbolsForBuffer(buffer: Buffer): List[Symbol] =
    (
      DocumentOutline.forBuffer(buffer) ++
        DocumentNavigation.bookmarkSymbols(buffer.annotations.bookmarks) ++
        DocumentNavigation.placeholderSymbols(buffer.annotations.placeholders)
    )
      .sortBy(symbol => (symbol.location.line, symbol.location.column, symbol.name))

  def commentPanelSymbols(state: AppState): List[Symbol] =
    state.activeBuffer.map(commentSymbolsForBuffer).getOrElse(Nil)

  def commentSymbolsForBuffer(buffer: Buffer): List[Symbol] =
    DocumentNavigation.commentSymbols(buffer.annotations.documentComments)
