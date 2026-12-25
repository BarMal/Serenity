package com.serenity.ui.terminal

import java.awt.font.{FontRenderContext, GlyphVector}
import java.awt.geom.AffineTransform
import java.awt.image.renderable.RenderableImage
import java.awt.image.{BufferedImage, BufferedImageOp, ImageObserver, RenderedImage}
import java.awt.{
  Color,
  Composite,
  Font,
  FontMetrics,
  Graphics,
  Graphics2D,
  GraphicsConfiguration,
  Image,
  Paint,
  Rectangle,
  RenderingHints,
  Shape,
  Stroke
}
import java.text.AttributedCharacterIterator
import java.util.concurrent.atomic.AtomicReference

/** Paints into `target` as `target` would, and notes every call that asks Java2D to draw text: what a component that
  * keeps text off Java2D must never make. Graphics made from it with `create` share its notes, as Swing paints a
  * component's children through such copies.
  */
final class TextCallRecordingGraphics private (target: Graphics2D, calls: AtomicReference[Vector[String]])
    extends Graphics2D:

  def textCalls: Vector[String] = calls.get()

  private def note(call: String): Unit = calls.updateAndGet(_ :+ call): Unit

  override def drawString(str: String, x: Int, y: Int): Unit =
    note(s"drawString($str)")
    target.drawString(str, x, y)
  override def drawString(str: String, x: Float, y: Float): Unit =
    note(s"drawString($str)")
    target.drawString(str, x, y)
  override def drawString(iterator: AttributedCharacterIterator, x: Int, y: Int): Unit =
    note("drawString(iterator)")
    target.drawString(iterator, x, y)
  override def drawString(iterator: AttributedCharacterIterator, x: Float, y: Float): Unit =
    note("drawString(iterator)")
    target.drawString(iterator, x, y)
  override def drawGlyphVector(glyphs: GlyphVector, x: Float, y: Float): Unit =
    note("drawGlyphVector")
    target.drawGlyphVector(glyphs, x, y)
  override def drawChars(data: Array[Char], offset: Int, length: Int, x: Int, y: Int): Unit =
    note(s"drawChars(${new String(data, offset, length)})")
    target.drawChars(data, offset, length, x, y)
  override def drawBytes(data: Array[Byte], offset: Int, length: Int, x: Int, y: Int): Unit =
    note("drawBytes")
    target.drawBytes(data, offset, length, x, y)

  override def create(): Graphics =
    new TextCallRecordingGraphics(target.create() match { case g: Graphics2D => g }, calls)

  override def draw(s: Shape): Unit = target.draw(s)
  override def drawImage(img: Image, xform: AffineTransform, obs: ImageObserver): Boolean =
    target.drawImage(img, xform, obs)
  override def drawImage(img: BufferedImage, op: BufferedImageOp, x: Int, y: Int): Unit = target.drawImage(img, op, x, y)
  override def drawRenderedImage(img: RenderedImage, xform: AffineTransform): Unit = target.drawRenderedImage(img, xform)
  override def drawRenderableImage(img: RenderableImage, xform: AffineTransform): Unit =
    target.drawRenderableImage(img, xform)
  override def fill(s: Shape): Unit                                             = target.fill(s)
  override def hit(rect: Rectangle, s: Shape, onStroke: Boolean): Boolean       = target.hit(rect, s, onStroke)
  override def getDeviceConfiguration: GraphicsConfiguration                    = target.getDeviceConfiguration
  override def setComposite(comp: Composite): Unit                              = target.setComposite(comp)
  override def setPaint(paint: Paint): Unit                                     = target.setPaint(paint)
  override def setStroke(s: Stroke): Unit                                       = target.setStroke(s)
  override def setRenderingHint(key: RenderingHints.Key, value: AnyRef): Unit   = target.setRenderingHint(key, value)
  override def getRenderingHint(key: RenderingHints.Key): AnyRef                = target.getRenderingHint(key)
  override def setRenderingHints(hints: java.util.Map[?, ?]): Unit              = target.setRenderingHints(hints)
  override def addRenderingHints(hints: java.util.Map[?, ?]): Unit              = target.addRenderingHints(hints)
  override def getRenderingHints: RenderingHints                                = target.getRenderingHints
  override def translate(x: Int, y: Int): Unit                                  = target.translate(x, y)
  override def translate(tx: Double, ty: Double): Unit                          = target.translate(tx, ty)
  override def rotate(theta: Double): Unit                                      = target.rotate(theta)
  override def rotate(theta: Double, x: Double, y: Double): Unit                = target.rotate(theta, x, y)
  override def scale(sx: Double, sy: Double): Unit                              = target.scale(sx, sy)
  override def shear(shx: Double, shy: Double): Unit                            = target.shear(shx, shy)
  override def transform(tx: AffineTransform): Unit                             = target.transform(tx)
  override def setTransform(tx: AffineTransform): Unit                          = target.setTransform(tx)
  override def getTransform: AffineTransform                                    = target.getTransform
  override def getPaint: Paint                                                  = target.getPaint
  override def getComposite: Composite                                          = target.getComposite
  override def setBackground(color: Color): Unit                                = target.setBackground(color)
  override def getBackground: Color                                             = target.getBackground
  override def getStroke: Stroke                                                = target.getStroke
  override def clip(s: Shape): Unit                                             = target.clip(s)
  override def getFontRenderContext: FontRenderContext                          = target.getFontRenderContext
  override def getColor: Color                                                  = target.getColor
  override def setColor(c: Color): Unit                                         = target.setColor(c)
  override def setPaintMode(): Unit                                             = target.setPaintMode()
  override def setXORMode(c: Color): Unit                                       = target.setXORMode(c)
  override def getFont: Font                                                    = target.getFont
  override def setFont(font: Font): Unit                                        = target.setFont(font)
  override def getFontMetrics(f: Font): FontMetrics                             = target.getFontMetrics(f)
  override def getClipBounds: Rectangle                                         = target.getClipBounds
  override def clipRect(x: Int, y: Int, width: Int, height: Int): Unit          = target.clipRect(x, y, width, height)
  override def setClip(x: Int, y: Int, width: Int, height: Int): Unit           = target.setClip(x, y, width, height)
  override def getClip: Shape                                                   = target.getClip
  override def setClip(clip: Shape): Unit                                       = target.setClip(clip)
  override def copyArea(x: Int, y: Int, width: Int, height: Int, dx: Int, dy: Int): Unit =
    target.copyArea(x, y, width, height, dx, dy)
  override def drawLine(x1: Int, y1: Int, x2: Int, y2: Int): Unit                = target.drawLine(x1, y1, x2, y2)
  override def fillRect(x: Int, y: Int, width: Int, height: Int): Unit           = target.fillRect(x, y, width, height)
  override def clearRect(x: Int, y: Int, width: Int, height: Int): Unit          = target.clearRect(x, y, width, height)
  override def drawRoundRect(x: Int, y: Int, width: Int, height: Int, arcWidth: Int, arcHeight: Int): Unit =
    target.drawRoundRect(x, y, width, height, arcWidth, arcHeight)
  override def fillRoundRect(x: Int, y: Int, width: Int, height: Int, arcWidth: Int, arcHeight: Int): Unit =
    target.fillRoundRect(x, y, width, height, arcWidth, arcHeight)
  override def drawOval(x: Int, y: Int, width: Int, height: Int): Unit = target.drawOval(x, y, width, height)
  override def fillOval(x: Int, y: Int, width: Int, height: Int): Unit = target.fillOval(x, y, width, height)
  override def drawArc(x: Int, y: Int, width: Int, height: Int, startAngle: Int, arcAngle: Int): Unit =
    target.drawArc(x, y, width, height, startAngle, arcAngle)
  override def fillArc(x: Int, y: Int, width: Int, height: Int, startAngle: Int, arcAngle: Int): Unit =
    target.fillArc(x, y, width, height, startAngle, arcAngle)
  override def drawPolyline(xPoints: Array[Int], yPoints: Array[Int], nPoints: Int): Unit =
    target.drawPolyline(xPoints, yPoints, nPoints)
  override def drawPolygon(xPoints: Array[Int], yPoints: Array[Int], nPoints: Int): Unit =
    target.drawPolygon(xPoints, yPoints, nPoints)
  override def fillPolygon(xPoints: Array[Int], yPoints: Array[Int], nPoints: Int): Unit =
    target.fillPolygon(xPoints, yPoints, nPoints)
  override def drawImage(img: Image, x: Int, y: Int, observer: ImageObserver): Boolean =
    target.drawImage(img, x, y, observer)
  override def drawImage(img: Image, x: Int, y: Int, width: Int, height: Int, observer: ImageObserver): Boolean =
    target.drawImage(img, x, y, width, height, observer)
  override def drawImage(img: Image, x: Int, y: Int, bgcolor: Color, observer: ImageObserver): Boolean =
    target.drawImage(img, x, y, bgcolor, observer)
  override def drawImage(
      img: Image,
      x: Int,
      y: Int,
      width: Int,
      height: Int,
      bgcolor: Color,
      observer: ImageObserver
  ): Boolean = target.drawImage(img, x, y, width, height, bgcolor, observer)
  override def drawImage(
      img: Image,
      dx1: Int,
      dy1: Int,
      dx2: Int,
      dy2: Int,
      sx1: Int,
      sy1: Int,
      sx2: Int,
      sy2: Int,
      observer: ImageObserver
  ): Boolean = target.drawImage(img, dx1, dy1, dx2, dy2, sx1, sy1, sx2, sy2, observer)
  override def drawImage(
      img: Image,
      dx1: Int,
      dy1: Int,
      dx2: Int,
      dy2: Int,
      sx1: Int,
      sy1: Int,
      sx2: Int,
      sy2: Int,
      bgcolor: Color,
      observer: ImageObserver
  ): Boolean = target.drawImage(img, dx1, dy1, dx2, dy2, sx1, sy1, sx2, sy2, bgcolor, observer)
  override def dispose(): Unit = target.dispose()

object TextCallRecordingGraphics:

  def over(image: BufferedImage): TextCallRecordingGraphics =
    new TextCallRecordingGraphics(image.createGraphics(), new AtomicReference(Vector.empty))
