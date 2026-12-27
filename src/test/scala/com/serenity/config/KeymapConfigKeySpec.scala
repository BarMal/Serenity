package com.serenity.config

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Every keymap action's on-disk key, which config files and sessions are written with (#2422). */
class KeymapConfigKeySpec extends AnyFlatSpec with Matchers:

  /** The derivation every key was written with until #2422: a capital after a lower-case letter or digit gets an
    * underscore, then the whole name is lower-cased.
    */
  private def writtenAs(caseName: String): String = caseName.replaceAll("([a-z0-9])([A-Z])", "$1_$2").toLowerCase

  private val actions: List[KeymapEventAction[?]] =
    EditorKeyAction.values.toList ++ ModalKeyAction.values.toList ++ CommandRunnerKeyAction.values.toList ++
      PanelKeyAction.values.toList ++ PeekKeyAction.values.toList

  "A keymap action's config key" should "be the key it was always written with, for every action" in {
    actions should not be empty
    actions.foreach { action =>
      withClue(s"$action: ")(action.configKey shouldBe action.configKeyOverride.getOrElse(writtenAs(action.toString)))
    }
  }

  it should "snake_case names the way the regex did, digits and runs of capitals included" in
    List("MoveLeft", "Copy", "Split2Panes", "openURLNow", "aBC", "a1B2C", "ABc", "x", "").foreach { name =>
      withClue(s"$name: ")(KeymapEventAction.deriveConfigKey(name) shouldBe writtenAs(name))
    }
