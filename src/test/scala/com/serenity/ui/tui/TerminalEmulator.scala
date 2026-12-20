package com.serenity.ui.tui

import java.nio.charset.StandardCharsets
import java.util.Base64

import scala.annotation.tailrec

import com.serenity.ui.color.RenderColor
import com.serenity.ui.layout.CharWidth
import com.serenity.ui.theme.TextStyle

/** A mock terminal, test-only: it interprets the escape sequences Serenity's TUI actually writes -- cursor positioning
  * and relative motion, erase, scroll regions with SU/SD, 24-bit SGR runs and their per-attribute resets,
  * DECTCEM/DECSCUSR, DEC private modes, OSC 52 clipboard writes -- and holds the result as a cell grid plus the
  * terminal-side state a real terminal would hold. This is what makes a TUI behaviour assertion a statement about the
  * screen ("row 4 reads `  1 hello`, the caret sits on cell (9, 4)") rather than a substring search over raw bytes,
  * which passes just as happily when content lands in the wrong place.
  *
  * Immutable: [[consume]] returns a new emulator, so a spec can hold a frame from before an interaction and compare it
  * against the frame after. Anything it does not recognise (the keyboard-protocol negotiation sequences, an unknown
  * private mode) is absorbed rather than printed, exactly as a terminal ignoring an unsupported control would.
  *
  * @param pending
  *   an escape sequence split across two [[consume]] calls, held until the rest of it arrives -- so consuming a byte
  *   stream in arbitrary chunks gives the same result as consuming it whole.
  */
final case class TerminalEmulator(
    frame: TerminalFrame,
    cursor: TerminalEmulator.Cursor,
    pen: TerminalEmulator.Pen,
    privateModes: Set[Int],
    osc52Payloads: Vector[String],
    title: Option[String],
    notifications: Vector[String],
    pending: String
):
  import TerminalEmulator.*

  def width: Int  = frame.width
  def height: Int = frame.height

  def consume(ansi: String): TerminalEmulator = interpret(this, pending + ansi)

  def cellAt(col: Int, row: Int): TerminalCell = frame(col, row)

  /** The row's printable text. A wide glyph contributes its own character and nothing for the continuation cell it
    * reserves, so the string reads the way the row looks rather than padding to the column count.
    */
  def rowText(row: Int): String = (0 until width).map(col => frame(col, row).text).mkString

  def rows: Vector[String] = (0 until height).map(rowText).toVector

  /** The first `(column, row)` at which `text` appears, in text offsets within the row -- which is the cell column too
    * for any row without a wide glyph to its left.
    */
  def find(text: String): Option[(Int, Int)] =
    rows.zipWithIndex.collectFirst { case (line, row) if line.contains(text) => (line.indexOf(text), row) }

  def rowsContaining(text: String): Vector[Int] =
    rows.zipWithIndex.collect { case (line, row) if line.contains(text) => row }

  def inAlternateScreen: Boolean     = privateModes.contains(AlternateScreenMode)
  def mouseTrackingEnabled: Boolean  = MouseModes.exists(privateModes.contains)
  def bracketedPasteEnabled: Boolean = privateModes.contains(BracketedPasteMode)
  def focusReportingEnabled: Boolean = privateModes.contains(FocusReportingMode)
  def synchronizedUpdate: Boolean    = privateModes.contains(SynchronizedUpdateMode)

  /** The whole grid as text, framed and row-numbered, with the caret's state spelled out underneath. Attached to every
    * failing screen assertion so a red test shows the terminal rather than a string mismatch.
    */
  def render: String =
    val border = "     +" + "-" * width + "+"
    val body   = rows.zipWithIndex.map((line, row) => f"$row%4d |$line%s".padTo(6 + width, ' ') + "|")
    val caretLine =
      s"caret row=${cursor.row} col=${cursor.col} visible=${cursor.visible} " +
        s"shape=${cursor.shape.map(_.toString).getOrElse("none")}"
    (border +: body :+ border :+ caretLine).mkString("\n")

object TerminalEmulator:

  /** The terminal's own caret: where it sits, whether DECTCEM has it shown, and the DECSCUSR shape parameter last
    * requested (`None` until the surface asks for one).
    */
  final case class Cursor(col: Int, row: Int, visible: Boolean, shape: Option[Int])

  /** The colours and style subsequent glyphs are drawn with -- the running SGR state. */
  final case class Pen(fg: RenderColor, bg: RenderColor, style: TextStyle)

  /** SGR 49 resets to the terminal's own background; `TerminalAnsiDiff` emits it for an alpha-0 background, so it reads
    * back as that same sentinel and an emit/replay round trip reproduces a transparent cell.
    */
  val TransparentBackground: RenderColor = RenderColor.fromRgba(0, 0, 0, 0)

  private val AlternateScreenMode    = 1049
  private val CursorVisibilityMode   = 25
  private val BracketedPasteMode     = 2004
  private val FocusReportingMode     = 1004
  private val SynchronizedUpdateMode = 2026
  private val MouseModes             = Set(1000, 1002, 1003, 1006)

  private val Esc = 0x1b.toChar
  private val Bel = 0x07.toChar

  def blank(
    width: Int,
    height: Int,
    fg: RenderColor = RenderColor.White,
    bg: RenderColor = RenderColor.Black
  ): TerminalEmulator =
    fromFrame(TerminalFrame.blank(width, height, fg, bg), fg, bg)

  def fromFrame(
    frame: TerminalFrame,
    fg: RenderColor = RenderColor.White,
    bg: RenderColor = RenderColor.Black
  ): TerminalEmulator =
    TerminalEmulator(
      frame = frame,
      cursor = Cursor(col = 0, row = 0, visible = true, shape = None),
      pen = Pen(fg, bg, TextStyle.normal),
      privateModes = Set.empty,
      osc52Payloads = Vector.empty,
      title = None,
      notifications = Vector.empty,
      pending = ""
    )

  /** One control sequence, split into the fields ECMA-48 defines: an optional private-parameter prefix (`?`, `>`, `<`,
    * `=`), the parameter and intermediate byte runs, and the final byte that selects the function.
    */
  final private case class Csi(
      prefix: Option[Char],
      params: String,
      intermediates: String,
      finalByte: Char,
      next: Int
  )

  final private case class Interp(
      cursor: Cursor,
      pen: Pen,
      modes: Set[Int],
      payloads: Vector[String],
      title: Option[String],
      notifications: Vector[String],
      region: Option[(Int, Int)]
  )

  /** The mutable cell array one [[interpret]] pass paints into; the immutable [[TerminalFrame]] is cut from it at the
    * end. Rows and columns outside the grid are ignored, as a real terminal clips a write past its edge.
    */
  final private class Grid(cells: Array[Array[TerminalCell]], val width: Int, val height: Int):

    def write(col: Int, row: Int, cell: TerminalCell): Unit =
      if col >= 0 && col < width && row >= 0 && row < height then cells(row)(col) = cell

    def read(col: Int, row: Int): Option[TerminalCell] =
      Option.when(col >= 0 && col < width && row >= 0 && row < height)(cells(row)(col))

    /** A combining mark composes onto the cell before column `col` (the leading cell, when that one is a wide glyph's
      * continuation) and moves nothing.
      */
    def composeMark(col: Int, row: Int, codePoint: Int): Unit =
      val back = read(col - 1, row).map(cell => if cell.span == CellSpan.Continuation then 2 else 1).getOrElse(1)
      read(col - back, row).foreach { base =>
        write(col - back, row, base.copy(marks = base.marks + String(Character.toChars(codePoint))))
      }

    def clear(fromIndex: Int, untilIndex: Int, pen: Pen): Unit =
      (math.max(0, fromIndex) until math.min(width * height, untilIndex))
        .foreach(index => write(index % width, index / width, TerminalCell.blank(pen.fg, pen.bg)))

    /** Scrolls rows `top..bottom` by `lines` (positive moves content up, SU; negative down, SD). Exposed rows are
      * blanked in the pen's background, as a terminal with back-colour-erase does.
      */
    def scroll(top: Int, bottom: Int, lines: Int, pen: Pen): Unit =
      val before = (top to bottom).map(row => cells(row).clone())
      (top to bottom).foreach { row =>
        val source = row + lines
        cells(row) =
          if source >= top && source <= bottom then before(source - top).clone()
          else Array.fill(width)(TerminalCell.blank(pen.fg, pen.bg))
      }

    def toFrame: TerminalFrame = TerminalFrame(width, height, cells.map(_.toVector).toVector)

  private def lineFeed(grid: Grid, state: Interp): Interp =
    state.region match
      case Some((top, bottom)) if state.cursor.row == bottom =>
        grid.scroll(top, bottom, 1, state.pen)
        state
      case _ => state.copy(cursor = state.cursor.copy(row = math.min(state.cursor.row + 1, grid.height - 1)))

  private def applyErase(grid: Grid, state: Interp, csi: Csi): Interp =
    val cursorIndex = state.cursor.row * grid.width + math.min(state.cursor.col, grid.width - 1)
    val rowStart    = state.cursor.row * grid.width
    val mode        = firstParam(csi.params, default = 0)
    csi.finalByte match
      case 'J' =>
        mode match
          case 0 => grid.clear(cursorIndex, grid.width * grid.height, state.pen)
          case 1 => grid.clear(0, cursorIndex + 1, state.pen)
          case _ => grid.clear(0, grid.width * grid.height, state.pen)
      case _ =>
        mode match
          case 0 => grid.clear(cursorIndex, rowStart + grid.width, state.pen)
          case 1 => grid.clear(rowStart, cursorIndex + 1, state.pen)
          case _ => grid.clear(rowStart, rowStart + grid.width, state.pen)
    state

  /** CUU/CUD/CUF/CUB/CHA: a count of 0 or none means 1, and the cursor stops at the screen edge. */
  private def moveCursor(cursor: Cursor, csi: Csi, width: Int, height: Int): Cursor =
    val count  = math.max(1, firstParam(csi.params, default = 1))
    val column = math.min(cursor.col, width - 1)
    csi.finalByte match
      case 'A' => cursor.copy(row = math.max(0, cursor.row - count))
      case 'B' => cursor.copy(row = math.min(height - 1, cursor.row + count))
      case 'C' => cursor.copy(col = math.min(width - 1, column + count))
      case 'D' => cursor.copy(col = math.max(0, column - count))
      case _   => cursor.copy(col = math.min(width - 1, count - 1))

  /** DECSTBM: sets the scroll region (1-based, inclusive) and homes the cursor. A malformed or full-screen region
    * leaves no region set.
    */
  private def setScrollRegion(state: Interp, params: String, height: Int): Interp =
    val fields = params.split(";", -1).toVector.map(_.toIntOption)
    val top    = fields.headOption.flatten.getOrElse(1) - 1
    val bottom = fields.lift(1).flatten.getOrElse(height) - 1
    val region =
      Option.when(top >= 0 && bottom < height && top < bottom && !(top == 0 && bottom == height - 1))((top, bottom))
    state.copy(cursor = state.cursor.copy(col = 0, row = 0), region = region)

  /** SU/SD scroll the current region, or the whole screen when none is set. */
  private def applyScroll(grid: Grid, state: Interp, csi: Csi): Interp =
    val count         = math.max(1, firstParam(csi.params, default = 1))
    val (top, bottom) = state.region.getOrElse((0, grid.height - 1))
    grid.scroll(top, bottom, if csi.finalByte == 'S' then count else -count, state.pen)
    state

  /** OSC 0/2 (title) and OSC 9 (notification) update dedicated `Interp` fields; every other OSC body is handled as
    * before, as a possible OSC 52 clipboard payload. Kept top-level rather than nested in `interpret` so that method
    * doesn't grow past its already-tracked architecture-ratchet baseline.
    */
  private def applyOsc(state: Interp, body: String): Interp =
    body.split(";", 2).toVector match
      case Vector(("0" | "2"), text) => state.copy(title = Some(text))
      case Vector("9", text)         => state.copy(notifications = state.notifications :+ text)
      case _                         => state.copy(payloads = state.payloads ++ osc52Payload(body))

  private def interpret(start: TerminalEmulator, ansi: String): TerminalEmulator =
    val width  = start.frame.width
    val height = start.frame.height
    val grid   = new Grid(Array.tabulate(height, width)((row, col) => start.frame(col, row)), width, height)

    def printCodePoint(state: Interp, codePoint: Int): Interp =
      if CharWidth.of(codePoint) == 0 then
        grid.composeMark(state.cursor.col, math.min(state.cursor.row, height - 1), codePoint)
        state
      else printBase(state, codePoint)

    def printBase(state: Interp, codePoint: Int): Interp =
      val glyphWidth = CharWidth.of(codePoint)
      val start =
        if state.cursor.col + glyphWidth > width then state.cursor.copy(col = 0, row = state.cursor.row + 1)
        else state.cursor
      val row  = math.min(start.row, height - 1)
      val span = if glyphWidth == 2 then CellSpan.Wide else CellSpan.Narrow
      grid.write(start.col, row, TerminalCell(codePoint, state.pen.fg, state.pen.bg, state.pen.style, span))
      if glyphWidth == 2 then
        grid.write(start.col + 1, row, TerminalCell.continuation(state.pen.fg, state.pen.bg, state.pen.style))
      state.copy(cursor = start.copy(col = start.col + glyphWidth, row = row))

    def applyCsi(state: Interp, csi: Csi): Interp =
      (csi.prefix, csi.intermediates, csi.finalByte) match
        case (None, "", 'H') | (None, "", 'f') =>
          state.copy(cursor = cupTarget(state.cursor, csi.params, width, height))
        case (None, "", 'J') | (None, "", 'K') => applyErase(grid, state, csi)
        case (None, "", 'm')                   => state.copy(pen = applySgr(state.pen, csi.params))
        case (None, "", 'A' | 'B' | 'C' | 'D' | 'G') =>
          state.copy(cursor = moveCursor(state.cursor, csi, width, height))
        case (None, "", 'r')       => setScrollRegion(state, csi.params, height)
        case (None, "", 'S' | 'T') => applyScroll(grid, state, csi)
        case (None, " ", 'q')      => state.copy(cursor = state.cursor.copy(shape = csi.params.toIntOption))
        case (Some('?'), "", 'h')  => applyPrivateModes(state, csi.params, set = true)
        case (Some('?'), "", 'l')  => applyPrivateModes(state, csi.params, set = false)
        case _                     => state

    @tailrec def loop(index: Int, state: Interp): (Int, Interp) =
      if index >= ansi.length then (index, state)
      else
        ansi(index) match
          case Esc if index + 1 < ansi.length && ansi(index + 1) == '[' =>
            scanCsi(ansi, index + 2) match
              case Some(csi) => loop(csi.next, applyCsi(state, csi))
              case None      => (index, state)
          case Esc if index + 1 < ansi.length && ansi(index + 1) == ']' =>
            scanOsc(ansi, index + 2) match
              case Some((body, next)) => loop(next, applyOsc(state, body))
              case None               => (index, state)
          case Esc if index + 1 < ansi.length => loop(index + 2, state)
          case Esc                            => (index, state)
          case '\r'                           => loop(index + 1, state.copy(cursor = state.cursor.copy(col = 0)))
          case '\n'                           => loop(index + 1, lineFeed(grid, state))
          case '\b' =>
            loop(index + 1, state.copy(cursor = state.cursor.copy(col = math.max(0, state.cursor.col - 1))))
          case '\t' =>
            val stop = math.min(width - 1, (state.cursor.col / 8 + 1) * 8)
            loop(index + 1, state.copy(cursor = state.cursor.copy(col = stop)))
          case char if char.isControl => loop(index + 1, state)
          case _ =>
            val codePoint = ansi.codePointAt(index)
            loop(index + Character.charCount(codePoint), printCodePoint(state, codePoint))

    val initial =
      Interp(start.cursor, start.pen, start.privateModes, start.osc52Payloads, start.title, start.notifications, None)
    val (consumedTo, finalState) = loop(0, initial)
    rebuild(grid, ansi, consumedTo, finalState)

  /** Assembles the emulator `interpret` produces from its loop's end state -- pulled out of `interpret` itself so that
    * method's line count stays under the architecture ratchet's tracked baseline for it.
    */
  private def rebuild(grid: Grid, ansi: String, consumedTo: Int, finalState: Interp): TerminalEmulator =
    TerminalEmulator(
      frame = grid.toFrame,
      cursor = finalState.cursor,
      pen = finalState.pen,
      privateModes = finalState.modes,
      osc52Payloads = finalState.payloads,
      title = finalState.title,
      notifications = finalState.notifications,
      pending = ansi.substring(consumedTo)
    )

  private def cupTarget(cursor: Cursor, params: String, width: Int, height: Int): Cursor =
    val fields = params.split(";", -1).toVector
    val row    = fields.headOption.flatMap(_.toIntOption).getOrElse(1) - 1
    val col    = fields.drop(1).headOption.flatMap(_.toIntOption).getOrElse(1) - 1
    cursor.copy(col = math.max(0, math.min(col, width - 1)), row = math.max(0, math.min(row, height - 1)))

  private def firstParam(params: String, default: Int): Int =
    params.split(";", -1).headOption.flatMap(_.toIntOption).getOrElse(default)

  private def applyPrivateModes(state: Interp, params: String, set: Boolean): Interp =
    params.split(";", -1).flatMap(_.toIntOption).foldLeft(state) { (current, mode) =>
      if mode == CursorVisibilityMode then current.copy(cursor = current.cursor.copy(visible = set))
      else current.copy(modes = if set then current.modes + mode else current.modes - mode)
    }

  private def applySgr(pen: Pen, params: String): Pen =
    val fields = if params.isEmpty then Array("0") else params.split(";", -1)

    @tailrec def loop(index: Int, current: Pen): Pen =
      if index >= fields.length then current
      else
        fields(index) match
          case "0" | "" => loop(index + 1, current.copy(style = TextStyle.normal))
          case "1"      => loop(index + 1, current.copy(style = current.style.copy(isBold = true)))
          case "3"      => loop(index + 1, current.copy(style = current.style.copy(isItalic = true)))
          case "4"      => loop(index + 1, current.copy(style = current.style.copy(isUnderlined = true)))
          case "22"     => loop(index + 1, current.copy(style = current.style.copy(isBold = false)))
          case "23"     => loop(index + 1, current.copy(style = current.style.copy(isItalic = false)))
          case "24"     => loop(index + 1, current.copy(style = current.style.copy(isUnderlined = false)))
          case "9"      => loop(index + 1, current.copy(style = current.style.copy(isStrikethrough = true)))
          case "29"     => loop(index + 1, current.copy(style = current.style.copy(isStrikethrough = false)))
          case "38"     => loop(index + 5, current.copy(fg = truecolor(fields, index)))
          case "48"     => loop(index + 5, current.copy(bg = truecolor(fields, index)))
          case "49"     => loop(index + 1, current.copy(bg = TransparentBackground))
          case _        => loop(index + 1, current)

    loop(0, pen)

  private def truecolor(fields: Array[String], index: Int): RenderColor =
    val channels = (2 to 4).map(offset => fields.lift(index + offset).flatMap(_.toIntOption).getOrElse(0))
    RenderColor.fromRgba(channels(0), channels(1), channels(2))

  private def isParamByte(char: Char): Boolean        = char >= 0x30 && char <= 0x3f
  private def isIntermediateByte(char: Char): Boolean = char >= 0x20 && char <= 0x2f
  private def isFinalByte(char: Char): Boolean        = char >= 0x40 && char <= 0x7e

  private def scanCsi(ansi: String, from: Int): Option[Csi] =
    val prefix     = Option.when(from < ansi.length && "?<>=".contains(ansi(from)))(ansi(from))
    val paramStart = from + prefix.size
    val paramEnd   = scanWhile(ansi, paramStart, isParamByte)
    val interEnd   = scanWhile(ansi, paramEnd, isIntermediateByte)
    Option.when(interEnd < ansi.length && isFinalByte(ansi(interEnd)))(
      Csi(
        prefix = prefix,
        params = ansi.substring(paramStart, paramEnd),
        intermediates = ansi.substring(paramEnd, interEnd),
        finalByte = ansi(interEnd),
        next = interEnd + 1
      )
    )

  @tailrec private def scanWhile(ansi: String, from: Int, predicate: Char => Boolean): Int =
    if from < ansi.length && predicate(ansi(from)) then scanWhile(ansi, from + 1, predicate) else from

  /** An OSC body and the index past its terminator -- BEL or ST (`ESC \`), both of which real terminals accept. */
  private def scanOsc(ansi: String, from: Int): Option[(String, Int)] =
    val bel = ansi.indexOf(Bel.toInt, from)
    val st  = ansi.indexOf(s"$Esc\\", from)
    (bel, st) match
      case (-1, -1)        => None
      case (b, -1)         => Some((ansi.substring(from, b), b + 1))
      case (-1, s)         => Some((ansi.substring(from, s), s + 2))
      case (b, s) if b < s => Some((ansi.substring(from, b), b + 1))
      case (_, s)          => Some((ansi.substring(from, s), s + 2))

  /** The decoded text of an `OSC 52 ; <selection> ; <base64>` clipboard write, or nothing for any other OSC. */
  private def osc52Payload(body: String): Option[String] =
    body.split(";", 3).toVector match
      case Vector("52", _, encoded) =>
        scala.util.Try(new String(Base64.getDecoder.decode(encoded), StandardCharsets.UTF_8)).toOption
      case _ => None

end TerminalEmulator
