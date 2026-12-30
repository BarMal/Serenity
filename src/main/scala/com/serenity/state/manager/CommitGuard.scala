package com.serenity.state.manager

import cats.effect.{IO, Ref}
import org.typelevel.log4cats.Logger

/** Checks that a state write runs on the dispatcher (#3240). A write elsewhere can overwrite an update queued there
  * meanwhile, such as a notice, which then silently never appears. Strict under the test build, so a spec that reaches
  * such a write fails; a warning in a running app, which must never stop for it.
  */
final private[manager] class CommitGuard(onDispatcher: IO[Boolean], mode: CommitGuard.Mode, logger: Logger[IO]):

  private val warned: Ref[IO, Boolean] = Ref.unsafe(false)

  def check: IO[Unit] =
    onDispatcher.flatMap {
      case true => IO.unit
      case false =>
        mode match
          case CommitGuard.Mode.Strict => IO.raiseError(CommitGuard.CommitOffDispatcher())
          case CommitGuard.Mode.Warn =>
            warned
              .getAndSet(true)
              .flatMap(already =>
                IO.unlessA(already)(
                  logger.warn(CommitGuard.CommitOffDispatcher())("[DISPATCH] State written off the dispatcher")
                )
              )
    }

private[manager] object CommitGuard:

  def over(dispatcher: StateManagerDispatcher, logger: Logger[IO]): CommitGuard =
    CommitGuard(dispatcher.onDispatcher, Mode.current, logger)

  final class CommitOffDispatcher
      extends IllegalStateException(
        "State was written off the dispatcher, where it can overwrite an update queued meanwhile (#3240); route it " +
          "through StateManagerDispatcher (dispatchUpdate, dispatchEffectResult or post)"
      )

  enum Mode:
    case Strict, Warn

  object Mode:

    /** Strict under the test build, which sets `serenity.test.tempRoot` for every suite. */
    def forProperties(properties: collection.Map[String, String]): Mode =
      if properties.contains("serenity.test.tempRoot") then Strict else Warn

    def current: Mode = forProperties(sys.props)
