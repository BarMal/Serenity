package com.serenity.ui.terminal

import java.awt.event.MouseEvent
import java.awt.image.BufferedImage
import java.awt.{Color, Font}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}
import javax.swing.{JComponent, JLabel, SwingUtilities}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SkiaChromeTitleSpec extends AnyFlatSpec with Matchers:

  private val Width  = 400
  private val Height = 30

  private def palette(foreground: Color): SwingWindow.ChromePalette =
    SwingWindow.ChromePalette(
      titleBackground = Color.BLACK,
      titleForeground = foreground,
      border = Color.BLACK,
      buttonHoverBackground = Color.BLACK,
      buttonPressedBackground = Color.BLACK,
      closeHoverBackground = Color.BLACK,
      closePressedBackground = Color.BLACK,
      closeHoverForeground = Color.BLACK,
      focusBorder = Color.BLACK
    )

  private val runNow: Runnable => Unit = _.run()

  final private class Setup(text: String, renderAhead: Runnable => Unit = runNow):
    val paletteRef = new AtomicReference(palette(Color.RED))
    val fontRef    = new AtomicReference(new Font(Font.SANS_SERIF, Font.PLAIN, 13))

    val title = new SkiaChromeTitle(
      text,
      () => paletteRef.get(),
      () => SkiaChromeTitle.TitleFont(fontRef.get().getName, fontRef.get().getSize2D),
      renderAhead,
      runNow
    )

    title.setSize(Width, Height)
    // The resize reaches the title as an event on the event thread, where it refreshes the title as production does
    // everything. Waiting it out keeps that refresh from racing the test thread's own calls below.
    SwingUtilities.invokeAndWait(() => ())

  private def painted(component: JComponent): (BufferedImage, Vector[String]) =
    val image    = new BufferedImage(component.getWidth, component.getHeight, BufferedImage.TYPE_INT_RGB)
    val graphics = TextCallRecordingGraphics.over(image)
    // Not `paint`: it goes through a buffer every component in the JVM shares, and another spec may be painting into it.
    try component.print(graphics)
    finally graphics.dispose()
    (image, graphics.textCalls)

  final private case class Ink(left: Int, top: Int, right: Int, bottom: Int, pixels: Vector[Int]):
    def centreX: Double = (left + right) / 2.0
    def centreY: Double = (top + bottom) / 2.0
    def width: Int      = right - left + 1
    def height: Int     = bottom - top + 1

  private def inkOf(image: BufferedImage, background: Int = 0): Option[Ink] =
    val points = for
      y <- 0 until image.getHeight
      x <- 0 until image.getWidth
      rgb = image.getRGB(x, y) & 0xffffff
      if rgb != background
    yield (x, y, rgb)
    Option.when(points.nonEmpty)(
      Ink(
        points.map(_._1).min,
        points.map(_._2).min,
        points.map(_._1).max,
        points.map(_._2).max,
        points.map(_._3).toVector
      )
    )

  private def drain(queue: AtomicReference[Vector[Runnable]], lastFirst: Boolean): Unit =
    val pending = queue.getAndSet(Vector.empty)
    if pending.nonEmpty then
      (if lastFirst then pending.reverse else pending).foreach(_.run())
      drain(queue, lastFirst)

  "The recording graphics" should "notice the Java2D text a label draws" in {
    val label = new JLabel("Serenity")
    label.setSize(Width, Height)
    painted(label)._2 should not be empty
  }

  "The Skia chrome title" should "paint its text without any Java2D text call" in {
    val setup = Setup("Serenity")
    painted(setup.title)._2 shouldBe empty
  }

  it should "paint the text centred in the palette's title colour" in {
    val setup = Setup("Serenity")
    val ink   = inkOf(painted(setup.title)._1).getOrElse(fail("no ink"))

    ink.centreX shouldBe (Width / 2.0 +- 2.0)
    ink.centreY shouldBe (Height / 2.0 +- Height / 4.0)
    ink.pixels.foreach(rgb => (rgb & 0xffff) shouldBe 0)
    ink.pixels.exists(rgb => (rgb >>> 16) >= 250) shouldBe true
  }

  it should "paint new text when the title changes" in {
    val setup       = Setup("Ab")
    val before      = inkOf(painted(setup.title)._1).getOrElse(fail("no ink"))
    val shownBefore = setup.title.shownForDiagnosis
    setup.title.showText("Ab and a good deal more")
    val after = inkOf(painted(setup.title)._1).getOrElse(fail("no ink"))

    withClue(
      s"before: ink ${before.left}..${before.right} x ${before.top}..${before.bottom}, $shownBefore; " +
        s"after: ink ${after.left}..${after.right} x ${after.top}..${after.bottom}, ${setup.title.shownForDiagnosis}: "
    )(after.width should be > before.width * 4)
  }

  it should "paint in the new colour when the palette changes" in {
    val setup = Setup("Serenity")
    setup.paletteRef.set(palette(Color.GREEN))
    setup.title.restyle()
    val ink = inkOf(painted(setup.title)._1).getOrElse(fail("no ink"))

    ink.pixels.foreach(rgb => (rgb & 0xff00ff) shouldBe 0)
    ink.pixels.exists(rgb => ((rgb >>> 8) & 0xff) >= 250) shouldBe true
  }

  it should "paint at the new size when the font size changes" in {
    val setup  = Setup("Serenity")
    val before = inkOf(painted(setup.title)._1).getOrElse(fail("no ink"))
    setup.fontRef.set(new Font(Font.SANS_SERIF, Font.PLAIN, 22))
    setup.title.restyle()
    val after = inkOf(painted(setup.title)._1).getOrElse(fail("no ink"))

    after.height should be > before.height * 3 / 2
  }

  it should "give screen readers the text it shows" in {
    val setup = Setup("Serenity")
    setup.title.getAccessibleContext.getAccessibleName shouldBe "Serenity"
    setup.title.showText("notes.md - Serenity")
    setup.title.getAccessibleContext.getAccessibleName shouldBe "notes.md - Serenity"
  }

  it should "end showing the latest text when the title changes while its first render is still running" in {
    val expected = painted(Setup("notes.md - Serenity").title)._1
    Seq(false, true).foreach { lastFirst =>
      val queue = new AtomicReference(Vector.empty[Runnable])
      val setup = Setup("Serenity", run => queue.updateAndGet(_ :+ run): Unit)
      setup.title.showText("notes.md - Serenity")
      drain(queue, lastFirst)
      val shown = painted(setup.title)._1

      withClue(s"renders finishing ${if lastFirst then "latest first" else "in order"}: ") {
        (0 until Height).forall(y =>
          (0 until Width).forall(x => shown.getRGB(x, y) == expected.getRGB(x, y))
        ) shouldBe true
      }
    }
  }

  "The custom chrome title bar" should "draw no Java2D text anywhere in it" in {
    val bar = titleBar(new AtomicInteger)
    bar.panel.setSize(Width + 200, Height)
    layOut(bar.panel)
    val (image, textCalls) = painted(bar.panel)

    textCalls shouldBe empty
    inkOf(image).map(_.pixels.exists(rgb => (rgb >>> 16) >= 250 && (rgb & 0xffff) == 0)) shouldBe Some(true)
  }

  it should "toggle maximize on a double click on the title and drag the window from it" in {
    val toggles = new AtomicInteger
    val bar     = titleBar(toggles)
    val title   = bar.title
    title.dispatchEvent(new MouseEvent(title, MouseEvent.MOUSE_CLICKED, 0L, 0, 10, 10, 2, false, MouseEvent.BUTTON1))

    toggles.get() shouldBe 1
    title.getMouseMotionListeners.toSet.intersect(bar.panel.getMouseMotionListeners.toSet) should not be empty
    title.getMouseListeners.toSet.intersect(bar.panel.getMouseListeners.toSet) should not be empty
  }

  /** `validate` lays out only a component with a native peer, which a title bar made for a spec has not. */
  private def layOut(container: java.awt.Container): Unit =
    container.doLayout()
    container.getComponents.foreach {
      case child: java.awt.Container => layOut(child)
      case _                         => ()
    }

  private def titleBar(toggles: AtomicInteger): ChromeTitleBar =
    val chromePalette = new AtomicReference(palette(Color.RED))
    new ChromeTitleBar(
      chromePalette,
      new AtomicBoolean(false),
      () => fail("the title bar asked for its frame"),
      () => new Font(Font.SANS_SERIF, Font.PLAIN, 13),
      () => new java.awt.Dimension(40, Height),
      () => new java.awt.Dimension(120, Height),
      () => new java.awt.Dimension(Width + 200, Height),
      () => toggles.incrementAndGet(): Unit,
      _ => (),
      "Serenity",
      runNow,
      runNow
    )
