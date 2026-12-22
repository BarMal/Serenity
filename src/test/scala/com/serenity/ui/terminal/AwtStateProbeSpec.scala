package com.serenity.ui.terminal

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AwtStateProbeSpec extends AnyFlatSpec with Matchers:

  "AwtStateProbe.describe" should "give each window's class and whether it is displayable and showing" in {
    val lines = AwtStateProbe.describe(
      "after 8 s",
      AwtStateProbe.State(
        List(
          AwtStateProbe.WindowState("javax.swing.JFrame", displayable = true, showing = false),
          AwtStateProbe.WindowState("java.awt.Window", displayable = false, showing = false)
        ),
        pendingEvent = None
      )
    )

    lines.head shouldBe "[SHUTDOWN] awt after 8 s: 2 window(s), no event waiting on the event queue"
    lines should contain("[SHUTDOWN]   javax.swing.JFrame displayable=true showing=false")
    lines should contain("[SHUTDOWN]   java.awt.Window displayable=false showing=false")
  }

  it should "name the event waiting at the head of the event queue" in {
    val lines = AwtStateProbe.describe("x", AwtStateProbe.State(Nil, Some("java.awt.event.InvocationEvent")))

    lines.head should include("0 window(s)")
    lines.head should include("event waiting: java.awt.event.InvocationEvent")
  }

  "AwtStateProbe.current" should "read the toolkit without throwing, whatever display the machine has" in {
    noException should be thrownBy AwtStateProbe.current()
  }

  it should "not look at the event queue when no window exists, as that would start a toolkit nobody started" in {
    val state = AwtStateProbe.current(
      windows = () => Nil,
      pendingEvent = () => fail("the event queue was read although no window exists")
    )

    state shouldBe AwtStateProbe.State(Nil, None)
  }

  it should "report the event waiting when a window exists" in {
    val window = AwtStateProbe.WindowState("javax.swing.JFrame", displayable = true, showing = true)
    val state  = AwtStateProbe.current(windows = () => List(window), pendingEvent = () => Some("some.Event"))

    state shouldBe AwtStateProbe.State(List(window), Some("some.Event"))
  }
