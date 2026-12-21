package com.serenity.ui.skia

import scala.util.Try

/** The Skiko and Skia builds on the class path, as Skiko reports them, for the places that must name them without
  * naming Skiko themselves. Skiko's jars carry no implementation version in their manifests, so this asks Skiko's own
  * `Version` rather than a package.
  */
object SkikoVersion:

  def current: Option[String] = reported(_.getSkiko)

  def skia: Option[String] = reported(_.getSkia)

  private def reported(field: org.jetbrains.skiko.Version => String): Option[String] =
    Try(Option(field(org.jetbrains.skiko.Version.INSTANCE))).toOption.flatten.filter(_.nonEmpty)
