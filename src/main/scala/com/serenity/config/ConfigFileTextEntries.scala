package com.serenity.config

import com.serenity.config.ConfigFileFormat.Entry

/** How the parts of [[ConfigFileFormat]]'s layout spell their entries. */
private[config] trait ConfigFileEntrySyntax:

  protected def field(key: String, doc: String): Entry = Entry.Field(key, doc)
  protected def section(text: String): Entry           = Entry.Comment(text)
  protected def blank: Entry                           = Entry.Blank

/** The part of the configuration file's layout for headings and chapter openings. */
private[config] object ConfigFileTextEntries extends ConfigFileEntrySyntax:

  private val headingAttributes: List[(String, Int => String)] = List(
    "size"         -> (level => s"Size of a level $level heading, as a multiple of the body size (1-8)"),
    "bold"         -> (level => s"Whether a level $level heading is bold"),
    "italic"       -> (level => s"Whether a level $level heading is italic"),
    "family"       -> (level => s"Font family of a level $level heading; auto uses the body's font"),
    "colour"       -> (level => s"Colour of a level $level heading"),
    "align"        -> (level => s"Alignment of a level $level heading"),
    "space_before" -> (level => s"Room above a level $level heading, in em of its own size (0-8)"),
    "space_after"  -> (level => s"Room below a level $level heading, in em of its own size (0-8)"),
    "underline"    -> (level => s"Whether a level $level heading is underlined"),
    "rule"         -> (level => s"Whether a line is drawn under a level $level heading")
  )

  private def headingLevel(level: Int): List[Entry] =
    headingAttributes.map((attribute, doc) => field(s"headings.h$level.$attribute", doc(level)))

  val headingsAndOpenings: List[Entry] = List(
    section(
      "Headings: every setting is auto (the default look) unless set. Bold, italic, underline and rule take auto, " +
        "true or false; align takes auto, left, centre, right or justify; colour takes auto (follow headings.colour), " +
        "text, heading (the theme's heading colour), accent, secondary, muted or #RRGGBB. A paragraph's own " +
        "alignment still wins. No space is added above the first line of a document or a page. A terminal has no " +
        "sizes and rounds space to whole rows, so auto there climbs a ladder: level 1 bold and underlined, 2 bold, " +
        "3 bold italic, and levels 4 to 6 bold in the accent, string and muted colours; set a key to take a level " +
        "off it. A rule in a terminal is a line of box-drawing cells in the row below the heading, which " +
        "space_after auto reserves"
    )
  ) ++ (1 to 6).toList.flatMap(headingLevel) ++ List(
    field(
      "headings.colour",
      "Colour of every heading: auto (rich-text headings in the text colour, Markdown headings in the heading " +
        "colour), text, heading, accent, secondary or muted, for both kinds of document"
    ),
    field("headings.damping", "Grow heading sizes more slowly above a body of damping_threshold points"),
    field("headings.damping_threshold", "Body size, in points before any device scale, above which damping starts"),
    field(
      "headings.on_style_change",
      "When a heading style changes and headings keep a different value of their own: ask (offer to bring them " +
        "along), apply (bring them along at once) or never"
    ),
    blank,
    section(
      "Chapter openings: the first paragraph after each chapter title (and, per scene_break, after a scene break) " +
        "can be set off. A document can override every one of these"
    ),
    field("openings.enabled", "Set off chapter openings"),
    field(
      "openings.letter",
      "The opening letter: drop, raised or hybrid (a raised letter that sinks hybrid_sink_lines lines)"
    ),
    field("openings.hybrid_sink_lines", "Lines a hybrid opening letter sinks (2-6)"),
    field("openings.small_caps", "Set an opening's first line in small capitals"),
    field(
      "openings.epigraph",
      "Which paragraphs count as an epigraph before the opening: auto, never or marker (only paragraphs carrying " +
        "epigraph_marker)"
    ),
    field("openings.epigraph_marker", "The marker that makes a paragraph an epigraph when epigraph is marker"),
    field("openings.scene_break", "How the paragraph after a scene break is set off: none, small-caps or full"),
    field(
      "openings.hand_drop_cap",
      "For an opening that already has a hand-made drop cap: hand, hand-small-caps or opening"
    )
  )
