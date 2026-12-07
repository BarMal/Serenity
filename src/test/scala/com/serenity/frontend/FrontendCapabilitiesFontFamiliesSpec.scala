package com.serenity.frontend

import java.util.concurrent.atomic.AtomicInteger

import com.serenity.app.AppRuntime
import com.serenity.keystroke.KeyboardFidelityTier
import com.serenity.ui.fonts.{FontFamilyCatalog, FontLoader}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

final class FrontendCapabilitiesFontFamiliesSpec extends AnyFlatSpec with Matchers:

  private val own = FontFamilyCatalog(monospace = List("Mono Z"), text = List("Serif Z"), ui = List("Sans Z"))

  "FrontendCapabilities" should "list the families AWT sees unless the frontend says otherwise" in
    List(FrontendCapabilities.gui, FrontendCapabilities.tui()).foreach { capabilities =>
      capabilities.fontFamilies.monospace shouldBe FontLoader.availableMonospaceFamilies
      capabilities.fontFamilies.text shouldBe FontLoader.availableTextFamilies
      capabilities.fontFamilies.ui shouldBe FontLoader.availableUiFamilies
    }

  it should "carry the families a frontend publishes" in {
    FrontendCapabilities.gui.copy(fontFamilies = own).fontFamilies shouldBe own
  }

  it should "reach the session published into state, with the file manager fact beside it" in {
    val published = AppRuntime.publishedCapabilities(GuiFrontend, fileOrFolderOpen = true, fontFamilies = own)

    published.fontFamilies shouldBe own
    published.opensFileOrFolder shouldBe true
    published.grid shouldBe MetricGrid.Pixels
  }

  it should "stay equal to itself once copied, so a comparison of capabilities still means something" in {
    FrontendCapabilities.gui.copy() shouldBe FrontendCapabilities.gui
    FrontendCapabilities.tui(KeyboardFidelityTier.Full) shouldBe FrontendCapabilities.tui(KeyboardFidelityTier.Full)
  }

  "FontFamilyCatalog" should "not read a list until it is asked for it" in {
    val reads = new AtomicInteger(0)
    val lazyCatalog = FontFamilyCatalog.lazily(
      monospace =
        reads.incrementAndGet(); List("Mono")
      ,
      text =
        reads.incrementAndGet(); List("Serif")
      ,
      ui =
        reads.incrementAndGet(); List("Sans")
    )
    reads.get shouldBe 0
    lazyCatalog.text shouldBe List("Serif")
    lazyCatalog.text shouldBe List("Serif")
    reads.get shouldBe 1
  }
