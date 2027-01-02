package com.serenity.testkit

import com.serenity.ui.color.RenderColor

/** How a colour looks to someone with full colour vision, and to someone missing one kind of cone: the severity 1.0
  * matrices of Machado, Oliveira and Fernandes (2009), applied to linear light.
  */
enum ColourVision(private val rows: List[List[Double]]):
  case Full extends ColourVision(List(List(1, 0, 0), List(0, 1, 0), List(0, 0, 1)))

  case Protanopia
      extends ColourVision(
        List(
          List(0.152286, 1.052583, -0.204868),
          List(0.114503, 0.786281, 0.099216),
          List(-0.003882, -0.048116, 1.051998)
        )
      )

  case Deuteranopia
      extends ColourVision(
        List(
          List(0.367322, 0.860646, -0.227968),
          List(0.280085, 0.672501, 0.047413),
          List(-0.011820, 0.042940, 0.968881)
        )
      )

  case Tritanopia
      extends ColourVision(
        List(
          List(1.255528, -0.076749, -0.178779),
          List(-0.078411, 0.930809, 0.147602),
          List(0.004733, 0.691367, 0.303900)
        )
      )

  def seen(colour: RenderColor): RenderColor =
    val light = List(colour.red, colour.green, colour.blue).map(ColourDifference.linear)
    val channels = rows.map { row =>
      val value   = row.lazyZip(light).map(_ * _).sum.max(0.0).min(1.0)
      val encoded = if value <= 0.0031308 then value * 12.92 else 1.055 * math.pow(value, 1 / 2.4) - 0.055
      math.round(encoded * 255).toInt
    }
    channels match
      case List(red, green, blue) => RenderColor.fromRgba(red, green, blue)
      case _                      => colour
