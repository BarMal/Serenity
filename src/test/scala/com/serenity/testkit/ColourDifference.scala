package com.serenity.testkit

import com.serenity.ui.color.RenderColor

/** How different two colours look: CIEDE2000 (Sharma, Wu and Dalal 2005) between their CIELAB values, D65 white. */
object ColourDifference:

  final case class Lab(l: Double, a: Double, b: Double)

  def between(first: RenderColor, second: RenderColor): Double = ciede2000(labOf(first), labOf(second))

  private[testkit] def linear(channel: Int): Double =
    val value = channel / 255.0
    if value <= 0.04045 then value / 12.92 else math.pow((value + 0.055) / 1.055, 2.4)

  private[testkit] def labOf(colour: RenderColor): Lab =
    val (red, green, blue) = (linear(colour.red), linear(colour.green), linear(colour.blue))
    val x                  = (0.4124564 * red + 0.3575761 * green + 0.1804375 * blue) / 0.95047
    val y                  = 0.2126729 * red + 0.7151522 * green + 0.0721750 * blue
    val z                  = (0.0193339 * red + 0.1191920 * green + 0.9503041 * blue) / 1.08883
    def f(t: Double): Double =
      if t > 216.0 / 24389.0 then math.cbrt(t) else (24389.0 / 27.0 * t + 16.0) / 116.0
    Lab(116 * f(y) - 16, 500 * (f(x) - f(y)), 200 * (f(y) - f(z)))

  private[testkit] def ciede2000(first: Lab, second: Lab): Double =
    def chroma(a: Double, b: Double): Double = math.hypot(a, b)
    def seventh(c: Double): Double =
      val power = math.pow(c, 7)
      math.sqrt(power / (power + math.pow(25.0, 7)))
    def hue(a: Double, b: Double): Double =
      if a == 0 && b == 0 then 0.0 else (math.toDegrees(math.atan2(b, a)) + 360) % 360
    def cos(degrees: Double): Double = math.cos(math.toRadians(degrees))
    def sin(degrees: Double): Double = math.sin(math.toRadians(degrees))

    val g              = 0.5 * (1 - seventh((chroma(first.a, first.b) + chroma(second.a, second.b)) / 2))
    val (a1, a2)       = ((1 + g) * first.a, (1 + g) * second.a)
    val (c1, c2)       = (chroma(a1, first.b), chroma(a2, second.b))
    val (h1, h2)       = (hue(a1, first.b), hue(a2, second.b))
    val grey           = c1 * c2 == 0
    val turn           = h2 - h1
    val deltaHue       = if grey then 0 else if turn > 180 then turn - 360 else if turn < -180 then turn + 360 else turn
    val deltaL         = second.l - first.l
    val deltaC         = c2 - c1
    val deltaH         = 2 * math.sqrt(c1 * c2) * sin(deltaHue / 2)
    val (meanL, meanC) = ((first.l + second.l) / 2, (c1 + c2) / 2)
    val meanHue =
      if grey then h1 + h2
      else if math.abs(turn) <= 180 then (h1 + h2) / 2
      else if h1 + h2 < 360 then (h1 + h2 + 360) / 2
      else (h1 + h2 - 360) / 2
    val t = 1 - 0.17 * cos(meanHue - 30) + 0.24 * cos(2 * meanHue) + 0.32 * cos(3 * meanHue + 6) -
      0.20 * cos(4 * meanHue - 63)
    val offMiddle = math.pow(meanL - 50, 2)
    val scaleL    = 1 + 0.015 * offMiddle / math.sqrt(20 + offMiddle)
    val scaleC    = 1 + 0.045 * meanC
    val scaleH    = 1 + 0.015 * meanC * t
    val rotation  = -2 * seventh(meanC) * sin(60 * math.exp(-math.pow((meanHue - 275) / 25, 2)))
    val (l, c, h) = (deltaL / scaleL, deltaC / scaleC, deltaH / scaleH)
    math.sqrt(l * l + c * c + h * h + rotation * c * h)
