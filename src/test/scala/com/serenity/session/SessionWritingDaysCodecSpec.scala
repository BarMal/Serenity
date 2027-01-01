package com.serenity.session

import java.time.LocalDate

import _root_.io.circe.parser.decode
import _root_.io.circe.syntax.*
import com.serenity.rope.Balance
import com.serenity.state.models.{AppState, DayTally}
import com.serenity.ui.theme.Theme
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Today's tally of words written (#3225) is part of the session, so a restart or a crash keeps it. */
class SessionWritingDaysCodecSpec extends AnyFlatSpec with Matchers:

  given Balance = Balance.default

  private val tallies = Map(
    "/books/night"  -> DayTally(LocalDate.of(2026, 12, 30), 84_000, 84_210, 260, 1_767_100_000_000L),
    "/notes/day.md" -> DayTally(LocalDate.of(2026, 12, 29), 10, 12, 2, 1_767_000_000_000L)
  )

  private val session: SessionState =
    val initial = AppState.initial
    SessionState.fromAppState(initial.copy(persisted = initial.persisted.copy(writingDays = tallies)))

  "SessionState" should "round-trip each tally through its JSON codec and back into the app state" in {
    val decoded = decode[SessionState](session.asJson.noSpaces).getOrElse(fail("did not decode"))

    SessionState.toAppState(decoded, Theme.default).persisted.writingDays shouldBe tallies
  }

  it should "restore a session written before tallies were kept as having none" in {
    val legacy = session.asJson.mapObject(_.remove("writingDays"))

    decode[SessionState](legacy.noSpaces).map(SessionState.toAppState(_, Theme.default).persisted.writingDays) shouldBe
      Right(Map.empty)
  }

  it should "drop a tally it cannot read rather than refuse the session" in {
    val damaged = session.asJson.mapObject(
      _.add("writingDays", Map("/notes/day.md" -> Map("date" -> "not a date")).asJson)
    )

    decode[SessionState](damaged.noSpaces).map(SessionState.toAppState(_, Theme.default).persisted.writingDays) shouldBe
      Right(Map.empty)
  }

end SessionWritingDaysCodecSpec
