# IME platform matrix

How each platform's input methods behave with the editor (#2008, #2349), and how to measure it.

## Turning the diagnostic on

```bash
SERENITY_IME_DIAGNOSTICS=1 serenity
```

The editor always listens for input-method events and answers the platform's requests (see
`docs/ime-composition-model.md`); this variable only adds the log below. It is how the matrix further down is filled in.
With it set, the windowed interface logs one line per event to the normal log (logger `ImeDiagnostics`, level INFO):

```
t=1760900000000 IME id=INPUT_METHOD_TEXT_CHANGED committed=2 length=4 caret=3 leading visible=none codePoints=[3053,3093,306B,3061] runs=[[0,2) plain; [2,4) CONVERTED selected]
t=1760900000001 KEY_TYPED char=3053 keyCode=0 modifiers=0
t=1760900000002 REQ getTextLocation offset=3 leading
```

Fields: `t` wall-clock millis; `id` the AWT event id; `committed` the event's committed character count; `length` the
whole text including the committed prefix; `caret` and `visible` as character index plus edge; `codePoints` hex, one
per code point, so astral characters show as one; `runs` the attribute runs, with the input-method highlight state
(`RAW`/`CONVERTED`) and whether the run is the selected clause. Text is never logged as characters.

The `REQ` lines record which `InputMethodRequests` methods the platform actually calls. The editor reports an empty
document (no reconversion, nothing to cancel) and places the candidate window at the primary caret.

## What to test, on each platform

Use a Japanese (Hiragana to Kanji) input method as the main case, and a Chinese Pinyin one for a second opinion.

1. Type `kanji` and convert to 漢字; check the events seen while composing, on conversion, and on commit.
2. Type a few characters, then move the editor cursor with the mouse before committing.
3. Type a few characters, then press Escape.
4. Type a few characters, then switch focus away from the window (click another application).
5. Commit a character outside the Basic Multilingual Plane (for example 𠮷, U+20BB7).
6. Switch input method while composing.
7. Hold a key that auto-repeats with the input method off, as a control.

## Matrix

Fill in one column per platform. Record the JDK version and vendor.

| Question | macOS | Windows | Linux IBus | Linux Fcitx |
| --- | --- | --- | --- | --- |
| Does `KEY_TYPED` carry committed text? | | | No: one input-method event per commit, inserted once | No: one input-method event per commit, inserted once |
| Which XIM style does the JDK pick? (X11 only) | n/a | n/a | On-the-spot (pre-edit callbacks) | On-the-spot, once Fcitx is set to offer it (below) |
| Does `endComposition` commit or discard? | | | Discards. Focus loss does too, but the event that says so only arrives with the next key | Not measured. Focus loss and switching engine commit |
| Does the platform stop drawing its own pre-edit once `InputMethodRequests` is non-null? | | | Yes, if it is non-null when the canvas takes focus | Yes, with the setting below |
| Which `REQ` methods are called, and how often? | | | None, so the candidate window sits at the window's bottom left | None, so the candidate window sits at the window's bottom left |
| Is the committed astral character delivered as one event or as two surrogate halves? | | | One event | Not measured |
| Does a commit after a cursor move arrive with a fresh `INPUT_METHOD_TEXT_CHANGED`? | | | Yes; the text goes where the composition began | Yes; the text goes where the composition began |

The Linux IBus column was run on 2026-12-22: IBus 1.5.29 under Xvfb and openbox, OpenJDK 25.0.5.1 (Ubuntu), engines
`kkc` (Japanese) and `libpinyin`, scale 1. HiDPI and tiling compositors are not covered.

The Linux Fcitx column was run on 2026-12-26: Fcitx 5.1.7 under Xvfb and openbox, OpenJDK 25.0.5.1 (Ubuntu), engines
KKC (Japanese) and Pinyin, scales 1 and 2, which behaved the same. Tiling compositors are not covered.

## Open questions

- **Does `KEY_TYPED` carry committed text?** If it does, committed text arrives twice, once as `KEY_TYPED` and once in the
  input-method event, and the editor must take only one. The log shows both lines for a single commit.
- **Which XIM style does the JDK pick?** On X11 the JDK chooses between on-the-spot, over-the-spot, off-the-spot and root
  window styles. Only the on-the-spot style delivers pre-edit text to the application; the others draw it in a separate
  platform window. Record which style is in use and whether `-Dawt.im.style=onthespot` changes the result.
- **Does `endComposition` commit or discard?** Observe what the platform does with uncommitted pre-edit text when the
  window loses focus or the input method is switched, and whether a final commit event precedes it.
- **Do platforms stop drawing their own pre-edit once `InputMethodRequests` is non-null?** Run each test with the flag
  off (the platform's own pre-edit window, or nothing) and on, and compare.

## Linux set-up notes

IBus: `GTK_IM_MODULE=ibus XMODIFIERS=@im=ibus`, daemon started with `ibus-daemon -drx`. Fcitx: `XMODIFIERS=@im=fcitx`.
The issue's acceptance run is IBus on the X11 toolkit (`SERENITY_TOOLKIT`).

With IBus 1.5.29's default settings, `libpinyin` text that has been committed stays drawn as pre-edit until the next
composition starts. IBus's X11 bridge never says the pre-edit is over, and a plain Xlib client sees the same. Starting the
daemon with `IBUS_ENABLE_SYNC_MODE=2` avoids it; `kkc` is not affected.

Fcitx 5 does not offer the on-the-spot style by default, so it draws the text being composed in a box of its own below
the window's bottom left corner. To compose inline, turn on **Use On The Spot Style** in the settings of Fcitx's X Input
Method addon (`UseOnTheSpot=True` in `~/.config/fcitx5/conf/xim.conf`) and restart Fcitx.
