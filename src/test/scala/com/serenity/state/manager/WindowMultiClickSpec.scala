package com.serenity.state.manager

import java.awt.event.InputEvent
import java.awt.{GraphicsEnvironment, Robot}
import java.util.concurrent.atomic.AtomicReference
import javax.swing.SwingUtilities

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.command.TextDisplayIntent
import com.serenity.config.WindowChromeMode
import com.serenity.diagnostics.FrameTimings
import com.serenity.input.InputRouter
import com.serenity.keystroke.events.Event
import com.serenity.keystroke.translators.TextEntryTranslator
import com.serenity.state.models.{CursorPosition, Selection}
import com.serenity.testkit.{AwaitCondition, DisplayExclusive, ReleasesStateManagers}
import com.serenity.ui.host.InputSettings
import com.serenity.ui.layout.ViewportSize
import com.serenity.ui.terminal.{SwingWindow, SwingWindowHost}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Double and triple clicks made with the real pointer on a real window (Xvfb in the Test job), so the click counts and
  * the drags of a hand that wobbles are the toolkit's own (#3297).
  */
class WindowMultiClickSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  private val text = Vector.tabulate(60)(line => s"Paragraph $line and so the story goes on").mkString("\n")

  /** Opens `text` behind a window's input, and clicks `clicks` times on the window with the pointer moving `wobble`
    * pixels while the button is down. The character clicked, and the selection it left.
    */
  private def clicked(clicks: Int, wobble: Int, typewriter: Boolean)(
    expected: (ClickedEditor, CursorPosition) => Selection
  ): Unit =
    assume(!GraphicsEnvironment.isHeadless, "A Swing window needs a display")
    DisplayExclusive:
      SwingWindowHost
        .resource(
          SwingWindow.DefaultMetrics,
          SwingWindow.DefaultMetrics,
          WindowChromeMode.Auto,
          None,
          FrameTimings(),
          "multi-click spec"
        )
        .use { host =>
          for
            editor <- ClickedEditor.open(acquire, text, None, ViewportSize(60, 20))
            _      <- IO.blocking(editor.set(TextDisplayIntent.SetTypewriterScrolling(typewriter)))
            metrics = editor.metrics
            router <- InputRouter.create[IO, Event](new TextEntryTranslator)
            input <- host.inputHandler(
              router,
              InputSettings(() => metrics, () => metrics, wheelScrollLines = () => 3, FrameTimings(), None)
            )
            at   <- IO.blocking(editor.point(0.8))
            word <- IO.blocking(editor.characterUnder(at))
            _ <- input.eventStream.evalMap(event => IO.blocking(editor.send(event))).compile.drain.background.surround {
              for
                origin <- canvasOrigin(host)
                _      <- IO.blocking(click(origin._1 + at._1, origin._2 + at._2, clicks, wobble))
                wanted <- IO.blocking(expected(editor, word))
                _ <- AwaitCondition
                  .awaitValue(IO.blocking(editor.selection), 5.seconds)(_.contains(wanted))
                  .handleErrorWith(_ => IO.blocking(editor.selection))
                  .map(_ shouldBe Some(wanted))
              yield ()
            }
          yield ()
        }
        .unsafeRunSync()

  private def canvasOrigin(host: com.serenity.ui.host.WindowHost): IO[(Int, Int)] =
    host match
      case swing: SwingWindowHost =>
        AwaitCondition
          .awaitValue(IO.blocking {
            val origin = new AtomicReference[Option[(Int, Int)]](None)
            SwingUtilities.invokeAndWait { () =>
              if swing.window.canvas.isShowing then
                val at = swing.window.canvas.getLocationOnScreen
                origin.set(Some((at.x, at.y)))
            }
            origin.get
          })(_.nonEmpty)
          .flatMap(origin => IO.fromOption(origin)(new IllegalStateException("the canvas is not showing")))
      case other => IO.raiseError(new IllegalStateException(s"expected a Swing host, got $other"))

  private def click(x: Int, y: Int, clicks: Int, wobble: Int): Unit =
    val robot = new Robot()
    robot.setAutoDelay(20)
    robot.waitForIdle()
    robot.mouseMove(x, y)
    (1 to clicks).foreach { count =>
      robot.mousePress(InputEvent.BUTTON1_DOWN_MASK)
      if wobble != 0 then robot.mouseMove(if count % 2 == 1 then x + wobble else x, y)
      robot.mouseRelease(InputEvent.BUTTON1_DOWN_MASK)
    }
    robot.waitForIdle()

  for
    typewriter <- List(false, true)
    wobble     <- List(0, 2, 5)
  do
    val how =
      s"with the pointer moving $wobble px and typewriter scrolling ${if typewriter then "on" else "off"}"
    s"A double click on a window $how" should "select the word" in
      clicked(clicks = 2, wobble, typewriter)(_.wordAt(_))

    s"A triple click on a window $how" should "select the line" in
      clicked(clicks = 3, wobble, typewriter)(_.lineAt(_))
