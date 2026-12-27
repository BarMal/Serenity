package com.serenity.config

/** The settings reference a user reads, `docs/user/config-reference.md`: every key `config.conf` can hold, with its
  * default and what it does, rendered from the same [[ConfigFileFormat]] layout that writes the file (#2029). Section
  * text becomes a paragraph, each run of settings under it a table.
  */
object ConfigReference:

  val Regenerate: String =
    "It is generated from ConfigFileFormat; regenerate it with sbt \"app/Test/runMain com.serenity.config.WriteConfigDocs\"."

  private val Header: List[String] = List(
    "<!-- Generated from ConfigFileFormat by WriteConfigDocs; edit the descriptions there, not here. -->",
    "# Settings reference",
    "",
    "Every setting `config.conf` can hold, with its default and what it does. Serenity writes the file itself and keeps",
    "a comment above each setting saying the same as this page. A setting you leave out keeps its default.",
    ""
  )

  private val TableHead: List[String] = List("| Key | Default | Description |", "|---|---|---|")

  final private case class Page(lines: Vector[String], section: Vector[String], inTable: Boolean):
    def text(line: String): Page = closeTable.copy(section = section :+ line)

    def row(key: String, default: String, doc: String): Page =
      val opened = if inTable then flushed else flushed.copy(lines = flushed.lines ++ TableHead, inTable = true)
      opened.copy(lines = opened.lines :+ s"| `${cell(key)}` | $default | ${prose(doc)} |")

    def closeTable: Page = if inTable then copy(lines = lines :+ "", inTable = false) else this

    def flushed: Page =
      if section.isEmpty then this
      else closeTable.copy(lines = closeTable.lines ++ Vector(section.mkString(" "), ""), section = Vector.empty)

  def render(running: AppConfig, osName: String = HotkeyOverrides.runningOs): String =
    val config = ConfigFileFormat.written(running)
    val body = ConfigFileFormat.entries.dropWhile {
      case ConfigFileFormat.Entry.Comment(_) => true
      case _                                 => false
    }
    val page = body.foldLeft(Page(Vector.empty, Vector.empty, inTable = false)) {
      case (page, ConfigFileFormat.Entry.Comment(text)) => page.text(text)
      case (page, ConfigFileFormat.Entry.Blank)         => page.flushed.closeTable
      case (page, ConfigFileFormat.Entry.Field(key, doc)) =>
        ConfigRegistry.find(key).fold(page)(field => page.row(key, value(field.setting(config)._2), doc))
      case (page, ConfigFileFormat.Entry.Group(keys, doc, settings, keyDoc)) =>
        settings(config, osName) match
          case Nil => page.row(keys, "none", doc)
          case written =>
            written.foldLeft(page)((page, setting) =>
              page.row(setting._1, value(setting._2), keyDoc(setting._1).getOrElse(doc))
            )
    }
    (Header ++ page.flushed.closeTable.lines.dropRightWhile(_.isEmpty)).mkString("", "\n", "\n")

  private def value(setting: HoconValue): String = s"`${cell(setting.rendered)}`"

  private def cell(text: String): String = text.replace("|", "\\|")

  /** Outside a code span GitHub reads `<id>` as an HTML tag and drops it. */
  private def prose(text: String): String = cell(text).replace("<", "&lt;").replace(">", "&gt;")

  extension (lines: Vector[String])
    private def dropRightWhile(blank: String => Boolean): Vector[String] = lines.reverse.dropWhile(blank).reverse
