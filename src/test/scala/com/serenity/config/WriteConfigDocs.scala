package com.serenity.config

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

/** Writes the two files generated from the settings layout, `docs/default-config.conf` and
  * `docs/user/config-reference.md`, as ConfigDefaultsSpec and ConfigReferenceSpec expect them:
  * `sbt "app/Test/runMain com.serenity.config.WriteConfigDocs"`.
  */
object WriteConfigDocs:

  def main(args: Array[String]): Unit =
    // Hotkey defaults depend on the running OS; the committed files hold the Ctrl-based ones (#1213).
    val canonical = AppConfig.default.withHotkeyConfig(HotkeyConfig.forOs("linux"))
    val root      = repositoryRoot(Paths.get("").toAbsolutePath)
    write(root.resolve("docs/default-config.conf"), ConfigFileFormat.render(canonical, "linux"))
    write(root.resolve("docs/user/config-reference.md"), ConfigReference.render(canonical, "linux"))

  /** `runMain` starts in the app project's own directory, the tests in the repository's. */
  private def repositoryRoot(from: Path): Path =
    Iterator
      .iterate(Option(from))(_.flatMap(path => Option(path.getParent)))
      .takeWhile(_.isDefined)
      .flatten
      .find(path => Files.isRegularFile(path.resolve("docs/default-config.conf")))
      .getOrElse(from)

  private def write(path: Path, text: String): Unit =
    val _ = Files.writeString(path, text, StandardCharsets.UTF_8)
