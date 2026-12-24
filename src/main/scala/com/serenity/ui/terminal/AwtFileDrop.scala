package com.serenity.ui.terminal

import java.awt.datatransfer.{DataFlavor, Transferable}
import java.lang.ref.WeakReference
import java.util.concurrent.atomic.AtomicReference

import com.serenity.input.FileDropHandler

/** The AWT side of the window's drop target, kept apart from AWT's drag events so it can be tested without a display:
  * which flavors are welcome, and the paths a `Transferable` carries, handed on to `handler` as one drop.
  */
final class AwtFileDrop private (
    handler: FileDropHandler,
    lastTaken: AtomicReference[Option[WeakReference[Transferable]]]
):

  def accepts(flavors: Array[DataFlavor]): Boolean = AwtDroppedPaths.offersPaths(flavors)

  def entered(flavors: Array[DataFlavor]): Boolean =
    handler.began(AwtDroppedPaths.describe(flavors))
    accepts(flavors)

  /** Whether the drop gave the editor anything to open. The same drop reaching here again, as it can through AWT's
    * nested drop targets, is reported as taken but not opened a second time; a new drag is a new [[Transferable]].
    */
  def handle(transferable: Transferable): Boolean =
    AwtDroppedPaths.from(transferable) match
      case Nil => false
      case paths =>
        val previous = lastTaken.getAndSet(Some(new WeakReference(transferable)))
        previous.exists(_.get eq transferable) || handler.completed(paths)

object AwtFileDrop:

  def apply(handler: FileDropHandler): AwtFileDrop = new AwtFileDrop(handler, new AtomicReference(None))
