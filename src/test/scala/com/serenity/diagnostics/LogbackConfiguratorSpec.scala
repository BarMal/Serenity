package com.serenity.diagnostics

import java.nio.file.{Files, Paths}
import java.util.ServiceLoader

import scala.jdk.CollectionConverters.*

import ch.qos.logback.classic.encoder.PatternLayoutEncoder
import ch.qos.logback.classic.joran.JoranConfigurator
import ch.qos.logback.classic.spi.{Configurator, ILoggingEvent}
import ch.qos.logback.classic.LoggerContext
import ch.qos.logback.core.rolling.{RollingFileAppender, TimeBasedRollingPolicy}
import ch.qos.logback.core.{Appender, OutputStreamAppender}
import com.serenity.TestTemp
import com.serenity.frontend.Frontend
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.slf4j.Logger

/** Logback is configured in code rather than by parsing `logback.xml`, which cost a launch about 23 ms before its first
  * frame (#2422). The configuration must be the one `logback.xml` describes, which stays the reference.
  */
class LogbackConfiguratorSpec extends AnyFlatSpec with Matchers:

  private val LevelProperty = "SERENITY_LOG_LEVEL"
  private val FileProperty  = "logback.configurationFile"

  /** Everything about a configured logback that the application relies on, in comparable form. */
  final private case class Described(
      rootLevel: String,
      appenders: List[(String, String)],
      encoderPatterns: List[(String, String)],
      appFile: Option[String],
      rolling: Option[List[String]]
  )

  private def field(target: AnyRef, name: String): String =
    Iterator
      .iterate[Class[?]](target.getClass)(_.getSuperclass)
      .takeWhile(_ != null)
      .flatMap(_.getDeclaredFields.find(_.getName == name))
      .nextOption()
      .map { found =>
        found.setAccessible(true)
        String.valueOf(found.get(target))
      }
      .getOrElse(fail(s"no field $name on ${target.getClass}"))

  private def described(context: LoggerContext): Described =
    val root      = context.getLogger(Logger.ROOT_LOGGER_NAME)
    val appenders = root.iteratorForAppenders().asScala.toList
    def patternOf(appender: Appender[ILoggingEvent]) = appender match
      case output: OutputStreamAppender[?] =>
        output.getEncoder match
          case encoder: PatternLayoutEncoder => encoder.getPattern
          case other                         => String.valueOf(other)
      case _ => ""
    val rollingFile = appenders.collectFirst { case file: RollingFileAppender[?] => file }
    Described(
      rootLevel = String.valueOf(root.getLevel),
      appenders = appenders.map(appender => appender.getName -> appender.getClass.getName),
      encoderPatterns = appenders.map(appender => appender.getName -> patternOf(appender)),
      appFile = rollingFile.map(_.getFile),
      rolling = rollingFile.map(_.getRollingPolicy).collect {
        case policy: TimeBasedRollingPolicy[?] =>
          List(
            policy.getFileNamePattern,
            String.valueOf(policy.getCompressionMode),
            policy.getMaxHistory.toString,
            field(policy, "maxFileSize"),
            field(policy, "totalSizeCap"),
            policy.getClass.getName
          )
      }
    )

  /** Runs `body` with the given JVM properties set, the log directory pointed at a fresh folder, then restores them. */
  private def withProperties[A](properties: (String, Option[String])*)(body: => A): A =
    val all = (LogLocation.OverrideProperty -> Some(TestTemp.directory("logback-configurator").toString)) +: properties
    val previous = all.map((key, _) => key -> Option(System.getProperty(key)))
    all.foreach((key, value) => value.fold(System.clearProperty(key))(System.setProperty(key, _)))
    try body
    finally
      previous.foreach((key, value) => value.fold(System.clearProperty(key))(System.setProperty(key, _)))
      ()

  private def fromXml(): LoggerContext =
    val context      = LoggerContext()
    val configurator = JoranConfigurator()
    configurator.setContext(context)
    configurator.doConfigure(getClass.getClassLoader.getResource("logback.xml"))
    context

  /** As the configurator decides, which depends on what is on the class path. */
  private def inCode(): (LoggerContext, Configurator.ExecutionStatus) =
    val context      = LoggerContext()
    val configurator = LogbackConfigurator()
    configurator.setContext(context)
    (context, configurator.configure(context))

  /** What the configurator builds, whatever the class path holds. */
  private def built(): LoggerContext =
    val context = LoggerContext()
    LogbackConfigurator.build(context)
    context

  private def bothWith(level: Option[String]): (Described, Described) =
    withProperties(LevelProperty -> level, FileProperty -> None) {
      val xml          = fromXml()
      val code         = built()
      val descriptions = (described(xml), described(code))
      xml.stop()
      code.stop()
      descriptions
    }

  "Logback configured in code" should "be configured as logback.xml describes" in {
    val (xml, code) = bothWith(None)
    code shouldBe xml
    code.appenders.map(_._1) shouldBe List("STDOUT", "APP_FILE")
  }

  it should "take SERENITY_LOG_LEVEL as logback.xml does, a value logback does not know included" in
    List("DEBUG", "WARN", "trace", "not-a-level", "").foreach { level =>
      withClue(s"$level: ") {
        val (xml, code) = bothWith(Some(level))
        code.rootLevel shouldBe xml.rootLevel
      }
    }

  it should "take the console filter a terminal launch attaches" in
    withProperties(LevelProperty -> None, FileProperty -> None) {
      val context = built()
      TuiConsoleLogFilter.install(context, Frontend.tuiLogRouting)
      val console = context.getLogger(Logger.ROOT_LOGGER_NAME).getAppender("STDOUT")
      console.getCopyOfAttachedFiltersList.asScala.map(_.getClass) shouldBe List(classOf[TuiConsoleLogFilter])
      context.stop()
    }

  it should "end the search for a configuration once it has configured logback" in
    withProperties(LevelProperty -> None, FileProperty -> None) {
      val (context, status) = inCode()
      status shouldBe Configurator.ExecutionStatus.DO_NOT_INVOKE_NEXT_IF_ANY
      context.stop()
    }

  it should "step aside for a configuration file named on the command line, configuring nothing" in
    withProperties(LevelProperty -> None, FileProperty -> Some("/somewhere/else.xml")) {
      val (context, status) = inCode()
      status shouldBe Configurator.ExecutionStatus.INVOKE_NEXT_IF_ANY
      context.getLogger(Logger.ROOT_LOGGER_NAME).iteratorForAppenders().asScala shouldBe empty
      context.stop()
    }

  it should "step aside for a logback-test.xml on the class path, as logback's own search would find it first" in {
    LogbackConfigurator.stepsAside(namedFile = None, testConfiguration = true) shouldBe true
    LogbackConfigurator.stepsAside(namedFile = Some("x.xml"), testConfiguration = false) shouldBe true
    LogbackConfigurator.stepsAside(namedFile = None, testConfiguration = false) shouldBe false
  }

  "The packaged application" should "name the configurator as logback's service, with no logback-test.xml to override it" in {
    val resources = Paths.get("src", "main", "resources")
    Files.readString(resources.resolve("META-INF/services/ch.qos.logback.classic.spi.Configurator")).trim shouldBe
      classOf[LogbackConfigurator].getName
    Files.exists(resources.resolve("logback-test.xml")) shouldBe false
  }

  it should "find the configurator as a service" in {
    ServiceLoader.load(classOf[Configurator]).iterator.asScala.map(_.getClass).toList should contain(
      classOf[LogbackConfigurator]
    )
  }
