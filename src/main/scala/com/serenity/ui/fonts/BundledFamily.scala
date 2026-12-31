package com.serenity.ui.fonts

/** A font family the application ships in the four usual faces, and the font lists that offer it.
  *
  * Bundling another is a line in [[BundledFamily.all]], its four files under `src/main/resources/fonts` named
  * `<filePrefix>-Regular.ttf` and so on, its licence there, and a row in `third-party/assets.tsv`. `nameInFile` is the
  * family its files call themselves where that is not `name`, as one optical size of a family does.
  */
final case class BundledFamily(
    name: String,
    filePrefix: String,
    offeredFor: BundledFamily.Use,
    nameInFile: Option[String] = None
)

object BundledFamily:

  enum Use:
    /** Text and the UI. */
    case Prose

    /** Code, so its characters are all one width. */
    case Code

    /** One width, and as much used for writing as for code: offered in every list. */
    case Both

  val all: List[BundledFamily] = List(
    BundledFamily(FontLoader.BundledProseFontFamily, "NotoSans", Use.Prose),
    BundledFamily(FontLoader.BundledSerifFontFamily, "NotoSerif", Use.Prose),
    BundledFamily("Courier Prime", "CourierPrime", Use.Prose),
    BundledFamily("Literata", "Literata", Use.Prose),
    BundledFamily("Newsreader", "Newsreader16pt", Use.Prose, nameInFile = Some("Newsreader 16pt")),
    BundledFamily("IBM Plex Mono", "IBMPlexMono", Use.Both),
    BundledFamily("JetBrains Mono", "JetBrainsMono", Use.Both)
  )

  val prose: List[String] = namesFor(Use.Prose)

  /** The code font first, whose files are not the usual four. */
  val code: List[String] = FontLoader.BundledCodeFontFamily :: namesFor(Use.Code)

  /** Whether the application ships `name` and so has already placed it in a list, whatever an installed copy says. */
  def ships(name: String): Boolean = (prose ++ code).exists(_.equalsIgnoreCase(name))

  private def namesFor(use: Use): List[String] =
    all.filter(family => family.offeredFor == use || family.offeredFor == Use.Both).map(_.name)
