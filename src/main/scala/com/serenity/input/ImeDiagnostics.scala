package com.serenity.input

/** Opt-in evidence log for input-method behaviour (issue #2008), enabled by `SERENITY_IME_DIAGNOSTICS=1`. It records
  * what each platform's input method delivers, so the composition design can be checked against real IBus, Fcitx, macOS
  * and Windows behaviour (see `docs/ime-platform-matrix.md`). Text is logged as code points, never as characters.
  */
object ImeDiagnostics:

  type Sink = String => Unit

  val EnvVar: String = "SERENITY_IME_DIAGNOSTICS"

  def enabled(env: Map[String, String]): Boolean =
    env.get(EnvVar).exists(value => value == "1" || value.equalsIgnoreCase("true"))

  def fromEnvironment(env: Map[String, String]): Option[Sink] =
    Option.when(enabled(env)) {
      val log = org.slf4j.LoggerFactory.getLogger("ImeDiagnostics")
      line => log.info(line)
    }
