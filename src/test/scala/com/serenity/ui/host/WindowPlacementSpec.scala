package com.serenity.ui.host

import java.nio.file.Files

import cats.effect.unsafe.implicits.global
import com.serenity.TestTemp
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Where a window reopens (#3231): the place, size and maximized state it last had, kept in `~/.serenity/window.json`
  * beside the other machine state, unless no screen it is on now would show enough of it.
  */
class WindowPlacementSpec extends AnyFlatSpec with Matchers:

  private val laptop   = ScreenArea(0, 0, 1920, 1080)
  private val external = ScreenArea(1920, 0, 2560, 1440)
  private val saved    = WindowPlacement(200, 150, 1400, 900, maximized = false)

  "A saved placement" should "reopen where it was when a screen still shows all of it" in {
    WindowPlacement.onScreens(saved, List(laptop)) shouldBe Some(saved)
  }

  it should "reopen where it was on a second screen that is still attached" in {
    val there = saved.copy(x = 2200, y = 100)
    WindowPlacement.onScreens(there, List(laptop, external)) shouldBe Some(there)
  }

  it should "reopen where it was when enough of it is still on a screen to take hold of" in {
    val mostlyOff = saved.copy(x = 1920 - WindowPlacement.MinVisibleWidth, y = 1080 - WindowPlacement.MinVisibleHeight)
    WindowPlacement.onScreens(mostlyOff, List(laptop)) shouldBe Some(mostlyOff)
  }

  it should "reopen centred on the first screen, at its size, when the screen it was on has gone" in {
    val onUnplugged = saved.copy(x = 2200, y = 100)
    WindowPlacement.onScreens(onUnplugged, List(laptop)) shouldBe
      Some(WindowPlacement((1920 - 1400) / 2, (1080 - 900) / 2, 1400, 900, maximized = false))
  }

  it should "reopen centred when too little of it is on any screen to take hold of" in {
    val barelyOn = saved.copy(x = 1920 - WindowPlacement.MinVisibleWidth + 1, y = 100)
    WindowPlacement.onScreens(barelyOn, List(laptop)).map(p => (p.x, p.y)) shouldBe
      Some(((1920 - 1400) / 2, (1080 - 900) / 2))
  }

  it should "shrink to the first screen when centred there and larger than it" in {
    val huge = WindowPlacement(3000, 0, 2560, 1440, maximized = true)
    WindowPlacement.onScreens(huge, List(laptop)) shouldBe Some(WindowPlacement(0, 0, 1920, 1080, maximized = true))
  }

  it should "keep the smallest size a window may have" in {
    val tiny = saved.copy(width = 10, height = 10)
    WindowPlacement.onScreens(tiny, List(laptop)).map(p => (p.width, p.height)) shouldBe
      Some((com.serenity.config.PreferredWindowSize.MinWidth, com.serenity.config.PreferredWindowSize.MinHeight))
  }

  it should "give no placement when there is no screen to put it on" in {
    WindowPlacement.onScreens(saved, Nil) shouldBe None
  }

  "The placement file" should "give back the placement written to it, maximized or not" in {
    val store = WindowPlacementStore(TestTemp.directory("window-placement").resolve("window.json"))
    store.write(saved).unsafeRunSync()
    store.readBlocking() shouldBe Some(saved)
    store.write(saved.copy(maximized = true)).unsafeRunSync()
    store.readBlocking() shouldBe Some(saved.copy(maximized = true))
  }

  it should "give no placement when there is no file yet" in {
    WindowPlacementStore(TestTemp.directory("window-placement-none").resolve("window.json"))
      .readBlocking() shouldBe None
  }

  it should "give no placement, rather than fail the start, when the file cannot be read" in {
    val path = TestTemp.directory("window-placement-corrupt").resolve("window.json")
    List("{not json", """{"version":1}""", """{"version":99,"x":1,"y":2,"width":800,"height":600,"maximized":false}""")
      .foreach { text =>
        Files.writeString(path, text)
        WindowPlacementStore(path).readBlocking() shouldBe None
      }
  }

  it should "live in ~/.serenity beside the other machine state" in {
    WindowPlacementStore.defaultPath shouldBe
      java.nio.file.Paths.get(System.getProperty("user.home"), ".serenity", "window.json")
  }
