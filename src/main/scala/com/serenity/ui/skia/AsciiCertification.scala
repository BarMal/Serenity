package com.serenity.ui.skia

import java.util.concurrent.CompletableFuture

import scala.util.Try

import org.jetbrains.skia.Typeface

/** What a face's layout tables say of its printable ASCII ([[AsciiTriggerDerivation]]): either nothing its shaping does
  * to such text reaches further than a pair except at one of its `triggers`, or the tables cannot say so.
  */
private[skia] enum AsciiCertification:
  case Certified(triggers: AsciiTriggers)
  case Refused

  /** Whether nothing in `chars` reaches further than a pair in the face's shaping: a cut in such text holds as the pair
    * across it does.
    */
  def readsOnlyPairsIn(chars: String): Boolean =
    this match
      case Certified(triggers) => AsciiAdvanceTable.isPrintableAscii(chars) && !triggers.matchesIn(chars)
      case Refused             => false

private[skia] object AsciiCertification:

  /** A derivation that fails refuses the face, as tables that cannot say would. */
  def of(typeface: Option[Typeface], ligatures: Boolean): AsciiCertification =
    typeface
      .flatMap(face => Try(AsciiTriggerDerivation.ofTypeface(face, ligatures)).toOption.flatMap(_.toOption))
      .fold(Refused)(Certified(_))

  /** The certification of `font`'s face once it is held ([[heldBy]]). */
  def heldFor(memos: ShapingMemos, font: ShapingFont): Option[AsciiCertification] =
    heldBy(memos, ShapingMemos.FaceKey(font.key.typeface, font.ligatures))(
      of(Option(font.font.getTypeface), font.ligatures)
    )

  /** The face's certification once it is held. The first ask starts it on the thread ASCII tables are read on, once per
    * face, and until it lands the caller decides as it would without one.
    */
  def heldBy(memos: ShapingMemos, face: ShapingMemos.FaceKey)(
    derive: => AsciiCertification
  ): Option[AsciiCertification] =
    Option(memos.certified.get(face)).orElse {
      val certifying = new CompletableFuture[AsciiCertification]()
      if Option(memos.certifying.putIfAbsent(face, certifying)).isEmpty then
        AsciiAdvanceTable.onReadingThread { () =>
          val certification = Try(derive).getOrElse(Refused)
          memos.certified.putIfAbsent(face, certification): Unit
          certifying.complete(certification): Unit
        }
      None
    }
