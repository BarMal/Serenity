package com.serenity.ui.sdl

import scala.concurrent.duration.*
import scala.sys.process.Process

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import com.serenity.keystroke.{InputKey, KeyStrokeInfo, Modifier}
import com.serenity.testkit.SdlNativeTest
import org.scalatest.DoNotDiscover
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Real keyboard layouts typed into the SDL window on a Wayland compositor (#2380), and into an X11 window under the
  * compositor's Xwayland (#3035): what each key gives the application, through SDL's text input and
  * [[SdlKeyTranslation]]. Keys are typed by ci/sdl3/vkbd, which sends the layout's own keymap and evdev codes, as a
  * physical keyboard would; under Xwayland the X server takes the same keymap from the compositor, so SDL's X11 backend
  * reads them through XKB as it would on any X server. `ci/sdl3/with-sway.sh` builds vkbd, and starts Xwayland with
  * `SERENITY_XWAYLAND=1`. Run with `sbt sdlNativeTest`; see [[SdlGlWindowSpec]].
  */
@DoNotDiscover
class SdlKeyboardLayoutsNativeSpec extends AnyFlatSpec with Matchers:

  private val onWayland = sys.env.contains("WAYLAND_DISPLAY")

  private lazy val onXwayland =
    onWayland && sys.env.contains("DISPLAY") && sdl.videoDrivers.contains("x11")

  private lazy val sdl: Sdl = Sdl.load(sys.props.toMap, java.nio.file.Files.exists(_)) match
    case Right(loaded) => loaded
    case Left(error)   => fail(s"libSDL3 did not load: ${error.describe}")

  private lazy val vkbd: String = sys.env.getOrElse(
    "SERENITY_VKBD",
    fail("ci/sdl3/with-sway.sh did not build the virtual keyboard: it needs libwayland-dev and libxkbcommon-dev")
  )

  // evdev codes, from linux/input-event-codes.h
  private val (keyQ, keyE, key7, key0, keyY, keyA, keyF)   = (16, 18, 8, 11, 21, 30, 33)
  private val (grave, equal, leftBrace, apostrophe, space) = (41, 13, 26, 40, 57)
  private val (leftCtrl, leftAlt, rightAlt)                = (29, 56, 100)

  private def tap(code: Int): List[String]                 = List(s"t$code")
  private def held(modifier: Int, code: Int): List[String] = List(s"p$modifier", s"t$code", s"r$modifier")

  /** What typing `keys` on the layout gave: the text SDL committed, and every stroke the window turned its events into.
    */
  final private case class Typed(text: String, strokes: List[KeyStrokeInfo])

  private def typing(window: SdlGlWindow, layout: String, variant: String, options: String, keys: List[String]) =
    for
      seen   <- IO.ref(Vector.empty[SdlEvent])
      reader <- window.events.evalMap(stamped => seen.update(_ :+ stamped.event)).compile.drain.start
      // A compositor applies a new keyboard's keymap a moment after it arrives; a key sent at once can be lost.
      status <- IO.blocking(Process(vkbd :: layout :: variant :: options :: "s300" :: keys).!)
      _      <- IO.sleep(300.millis)
      _      <- reader.cancel
      events <- seen.get
    yield
      withClue(s"vkbd exited with $status")(status shouldBe 0)
      Typed(
        events.collect { case SdlEvent.TextInput(text) => text }.mkString,
        events.toList.flatMap(SdlKeyTranslation.keystrokes)
      )

  private def typed(layout: String, variant: String, options: String)(keys: List[String]): Typed =
    typedOn("wayland")(layout, variant, options)(keys)

  private def typedOnX11(layout: String, variant: String, options: String)(keys: List[String]): Typed =
    typedOn("x11")(layout, variant, options)(keys)

  private def typedOn(driver: String)(layout: String, variant: String, options: String)(keys: List[String]): Typed =
    SdlGlWindow
      .open(sdl, SdlGlWindow.Settings("serenity", 320, 240, Some(driver)))
      .evalMap(opened => IO.fromEither(opened.leftMap(error => new AssertionError(error.describe))))
      .use(window =>
        window.clearAndSwap(0f, 0f, 0f) *> IO.sleep(300.millis) *> typing(window, layout, variant, options, keys)
      )
      .timeout(30.seconds)
      .unsafeRunSync()

  private def character(char: Char, modifiers: Modifier*) =
    KeyStrokeInfo(InputKey.Character, Some(char), modifiers.toSet)

  private def text(value: String): Typed = Typed(value, value.toList.map(character(_)))

  "AltGr on a European layout" should "type its character and nothing else" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to type into")
    typed("de", "", "")(held(rightAlt, keyQ)) shouldBe text("@")
    typed("de", "", "")(held(rightAlt, keyE)) shouldBe text("€")
    typed("de", "", "")(held(rightAlt, key7)) shouldBe text("{")
    typed("fr", "", "")(held(rightAlt, key0)) shouldBe text("@")
    typed("us", "intl", "")(held(rightAlt, keyE)) shouldBe text("é")
  }

  it should "be a plain Alt where the layout's options make it one" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to type into")
    typed("de", "", "lv3:ralt_alt")(held(rightAlt, keyQ)) shouldBe Typed("", List(character('q', Modifier.Alt)))
  }

  "A hotkey" should "follow the letter the layout puts on the key, as the Swing window's does" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to type into")
    typed("de", "", "")(held(leftCtrl, keyY)) shouldBe Typed("", List(character('z', Modifier.Ctrl)))
    typed("fr", "", "")(held(leftCtrl, keyA)) shouldBe Typed("", List(character('q', Modifier.Ctrl)))
    typed("us", "", "")(held(leftAlt, keyF)) shouldBe Typed("", List(character('f', Modifier.Alt)))
  }

  "A dead key" should "compose with the next key, sending only what it composes" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to type into")
    typed("de", "", "")(tap(grave) ++ tap(keyE)) shouldBe text("ê")
    typed("de", "", "")(tap(equal) ++ tap(keyE)) shouldBe text("é")
    typed("de", "", "")(tap(grave) ++ tap(space)) shouldBe text("^")
    typed("fr", "", "")(tap(leftBrace) ++ tap(keyE)) shouldBe text("ê")
    typed("us", "intl", "")(tap(apostrophe) ++ tap(keyE)) shouldBe text("é")
  }

  "The compose key" should "compose the keys after it" taggedAs SdlNativeTest in {
    assume(onWayland, "no Wayland compositor to type into")
    typed("us", "", "compose:ralt")(tap(rightAlt) ++ tap(apostrophe) ++ tap(keyE)) shouldBe text("é")
  }

  "AltGr on a European layout in an X11 window" should "type its character and nothing else" taggedAs SdlNativeTest in {
    assume(onXwayland, "no Xwayland, or this libSDL3 has no X11")
    typedOnX11("de", "", "")(held(rightAlt, keyQ)) shouldBe text("@")
    typedOnX11("de", "", "")(held(rightAlt, keyE)) shouldBe text("€")
    typedOnX11("de", "", "")(held(rightAlt, key7)) shouldBe text("{")
    typedOnX11("fr", "", "")(held(rightAlt, key0)) shouldBe text("@")
    typedOnX11("us", "intl", "")(held(rightAlt, keyE)) shouldBe text("é")
  }

  it should "be a plain Alt where the layout's options make it one" taggedAs SdlNativeTest in {
    assume(onXwayland, "no Xwayland, or this libSDL3 has no X11")
    typedOnX11("de", "", "lv3:ralt_alt")(held(rightAlt, keyQ)) shouldBe Typed("", List(character('q', Modifier.Alt)))
  }

  "A hotkey in an X11 window" should "follow the letter the layout puts on the key" taggedAs SdlNativeTest in {
    assume(onXwayland, "no Xwayland, or this libSDL3 has no X11")
    typedOnX11("de", "", "")(held(leftCtrl, keyY)) shouldBe Typed("", List(character('z', Modifier.Ctrl)))
    typedOnX11("fr", "", "")(held(leftCtrl, keyA)) shouldBe Typed("", List(character('q', Modifier.Ctrl)))
    typedOnX11("us", "", "")(held(leftAlt, keyF)) shouldBe Typed("", List(character('f', Modifier.Alt)))
  }

  "A dead key in an X11 window" should "compose with the next key, sending only what it composes" taggedAs SdlNativeTest in {
    assume(onXwayland, "no Xwayland, or this libSDL3 has no X11")
    typedOnX11("de", "", "")(tap(grave) ++ tap(keyE)) shouldBe text("ê")
    typedOnX11("de", "", "")(tap(equal) ++ tap(keyE)) shouldBe text("é")
    typedOnX11("de", "", "")(tap(grave) ++ tap(space)) shouldBe text("^")
    typedOnX11("fr", "", "")(tap(leftBrace) ++ tap(keyE)) shouldBe text("ê")
    typedOnX11("us", "intl", "")(tap(apostrophe) ++ tap(keyE)) shouldBe text("é")
  }

  "The compose key in an X11 window" should "compose the keys after it" taggedAs SdlNativeTest in {
    assume(onXwayland, "no Xwayland, or this libSDL3 has no X11")
    typedOnX11("us", "", "compose:ralt")(tap(rightAlt) ++ tap(apostrophe) ++ tap(keyE)) shouldBe text("é")
  }
