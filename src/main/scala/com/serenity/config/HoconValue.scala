package com.serenity.config

import scala.jdk.CollectionConverters.*

import com.typesafe.config.{ConfigFactory, ConfigRenderOptions, ConfigValue, ConfigValueFactory}

/** A setting's value, in both the forms the config file needs it, and as the plain `text` the loader reads back.
  *
  * `config` is the library's own representation, which decides whether a file carrying this setting can be read back.
  * `rendered` is the text the file carries, derived from that representation rather than written by hand -- quoting and
  * escaping are the library's problem, not this module's. Both are made on demand: they can cost a parse each, which
  * the settings rows, needing only `text`, would pay for every setting.
  */
final class HoconValue private (val text: String, asConfig: => ConfigValue, asRendered: => String):
  lazy val config: ConfigValue = asConfig
  lazy val rendered: String    = asRendered

  override def equals(other: Any): Boolean =
    other match
      case that: HoconValue => text == that.text && rendered == that.rendered
      case _                => false

  override def hashCode: Int = text.hashCode

object HoconValue:

  /** The bare spelling where it is both readable and means the same thing, the library's quoted one otherwise.
    *
    * Most config values (`breathe`, `frosted`, `off`) read better unquoted, and that is the spelling this file has
    * always used. Two things have to hold for the quotes to go, and they answer different questions: the characters
    * decide whether a reader would find the bare form clearer, and parsing the bare form back decides whether it still
    * says the same thing. The second is what a character rule alone got wrong -- an unquoted comma turned a segment
    * list into a file the parser rejected, taking every other setting in it down to defaults.
    *
    * "Says the same thing" is judged the way the loader reads a value (`FieldCodec.flatten`), not by the library's
    * `getString`, which hands back the text as typed: `4e9` is a string to one and the number 4000000000 to the other.
    */
  def string(value: String): HoconValue =
    HoconValue(value, ConfigValueFactory.fromAnyRef(value), spelling(value))

  private def spelling(value: String): String =
    val legible = value.nonEmpty && value.forall(char => char.isLetterOrDigit || "_./-".contains(char))
    val faithful =
      legible && (try FieldCodec.flatten(ConfigFactory.parseString(s"probe = $value").getValue("probe")) == value
      catch case _: Exception => false)
    if faithful then value else quoted(value)

  private def quoted(value: String): String =
    ConfigValueFactory.fromAnyRef(value).render(ConfigRenderOptions.concise())

  /** Numbers are written as Scala spells them; the library keeps the text it parsed, so the two agree.
    *
    * `fromAnyRef` would not: it renders a `Double` of 12 as `12`, and widens a `Float` of 0.18f to
    * `0.18000000715255737`.
    */
  def number(value: Double): HoconValue = decimal(value.toString)
  def number(value: Float): HoconValue  = decimal(value.toString)
  def number(value: Int): HoconValue    = numberText(value.toString, value.toString)
  def number(value: Long): HoconValue   = numberText(value.toString, value.toString)

  /** The library reads a decimal with nothing after the point as a whole number, so 59.0 comes back as `59`. */
  private def decimal(written: String): HoconValue =
    val value = written.toDouble
    numberText(if value.toLong == value then value.toLong.toString else value.toString, written)

  private def numberText(read: String, written: String): HoconValue =
    HoconValue(read, ConfigFactory.parseString(s"probe = $written").getValue("probe"), written)

  def boolean(value: Boolean): HoconValue =
    HoconValue(value.toString, ConfigValueFactory.fromAnyRef(value), value.toString)

  /** List elements are always quoted: they are free text, and a bare one would run into the separator. */
  def list(values: List[String]): HoconValue =
    HoconValue(
      values.mkString(","),
      ConfigValueFactory.fromAnyRef(values.asJava),
      values.map(quoted).mkString("[", ", ", "]")
    )

  /** `auto` is how this file spells "no value set" for the settings that have such a state. */
  def optionalNumber(value: Option[Double]): HoconValue = value.fold(string("auto"))(number)
  def optionalCount(value: Option[Int]): HoconValue     = value.fold(string("auto"))(number)

  /** An empty string is how it spells the same thing for the ones that predate that convention. */
  def optionalString(value: Option[String]): HoconValue = string(value.getOrElse(""))
