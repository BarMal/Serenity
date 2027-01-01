package com.serenity.perf

import com.serenity.command.{CommandRegistry, CommandRunner}
import com.serenity.config.AppConfig

/** What the size of the settings tree costs outside a search: opening Settings, which builds the tree, and changing a
  * value, which builds it again from the new config. Each ends with the read the renderer makes.
  */
private[perf] object SettingsTreeBenchmarks:

  private lazy val registry = CommandRegistry.default
  private lazy val opened   = open()
  private val changed = AppConfig.conventional.withLineNumbers(!AppConfig.conventional.surfaceConfig.showLineNumbers)

  private def open(): CommandRunner =
    CommandRunner.empty
      .copy(fontFamilies = CommandRunnerBenchmarks.fontCatalog)
      .activate(registry, AppConfig.conventional)
      .openSettings

  def benchmarks(): List[BenchmarkRunner.Benchmark] =
    List(
      BenchmarkRunner.Benchmark(
        "command_runner.settings_tree.open",
        3,
        20,
        () => assert(open().settingsSurfaceItems.size > 5),
        () => open().settingsSurfaceItems
      ),
      BenchmarkRunner.Benchmark(
        "command_runner.settings_tree.value_changed",
        3,
        20,
        () => assert(opened.updateInputItems(changed).settingsSurfaceItems.size > 5),
        () => opened.updateInputItems(changed).settingsSurfaceItems
      )
    )
