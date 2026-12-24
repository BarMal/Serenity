package com.serenity.diagnostics

import ch.qos.logback.classic.encoder.PatternLayoutEncoder
import ch.qos.logback.classic.spi.{Configurator, ILoggingEvent}
import ch.qos.logback.classic.{Level, LoggerContext}
import ch.qos.logback.core.ConsoleAppender
import ch.qos.logback.core.rolling.{RollingFileAppender, SizeAndTimeBasedRollingPolicy}
import ch.qos.logback.core.spi.ContextAwareBase
import ch.qos.logback.core.util.FileSize
import org.slf4j.Logger

/** Builds the configuration `logback.xml` describes, in code: parsing the XML cost a launch about 23 ms before its
  * first frame (#2422). `logback.xml` stays as the reference this is held to, and is what a configuration named with
  * `-Dlogback.configurationFile` replaces, as before.
  */
final class LogbackConfigurator extends ContextAwareBase with Configurator:

  override def configure(context: LoggerContext): Configurator.ExecutionStatus =
    val namedFile         = Option(System.getProperty(LogbackConfigurator.NamedFileProperty))
    val testConfiguration = Option(getClass.getClassLoader.getResource("logback-test.xml")).isDefined
    if LogbackConfigurator.stepsAside(namedFile, testConfiguration) then Configurator.ExecutionStatus.INVOKE_NEXT_IF_ANY
    else
      LogbackConfigurator.build(context)
      Configurator.ExecutionStatus.DO_NOT_INVOKE_NEXT_IF_ANY

object LogbackConfigurator:

  private val NamedFileProperty = "logback.configurationFile"
  private val LevelVariable     = "SERENITY_LOG_LEVEL"

  /** Logback's own search finds a named configuration, then `logback-test.xml`, before `logback.xml`. */
  def stepsAside(namedFile: Option[String], testConfiguration: Boolean): Boolean =
    namedFile.isDefined || testConfiguration

  /** What `logback.xml` describes, built into `context`. */
  def build(context: LoggerContext): Unit =
    val root = context.getLogger(Logger.ROOT_LOGGER_NAME)
    root.setLevel(Level.toLevel(levelName))
    root.addAppender(console(context))
    root.addAppender(appFile(context, LogLocation.current.toString))

  // `${SERENITY_LOG_LEVEL:-INFO}` in logback.xml: a JVM property, else the environment, else INFO.
  private def levelName: String =
    Option(System.getProperty(LevelVariable)).orElse(sys.env.get(LevelVariable)).getOrElse("INFO")

  private def encoder(context: LoggerContext, pattern: String): PatternLayoutEncoder =
    val built = new PatternLayoutEncoder()
    built.setContext(context)
    built.setPattern(pattern)
    built.start()
    built

  /** Named STDOUT, the name [[TuiConsoleLogFilter]] finds it by. */
  private def console(context: LoggerContext): ConsoleAppender[ILoggingEvent] =
    val appender = new ConsoleAppender[ILoggingEvent]()
    appender.setContext(context)
    appender.setName("STDOUT")
    appender.setEncoder(encoder(context, "%d{HH:mm:ss.SSS} [%thread] %-5level %logger{36} - %msg%n"))
    appender.start()
    appender

  private def appFile(context: LoggerContext, directory: String): RollingFileAppender[ILoggingEvent] =
    val appender = new RollingFileAppender[ILoggingEvent]()
    appender.setContext(context)
    appender.setName("APP_FILE")
    appender.setFile(s"$directory/serenity.log")
    val policy = new SizeAndTimeBasedRollingPolicy[ILoggingEvent]()
    policy.setContext(context)
    policy.setParent(appender)
    policy.setFileNamePattern(s"$directory/serenity.%d{yyyy-MM-dd}.%i.log.gz")
    policy.setMaxFileSize(FileSize.valueOf("5MB"))
    policy.setMaxHistory(14)
    policy.setTotalSizeCap(FileSize.valueOf("50MB"))
    policy.start()
    appender.setRollingPolicy(policy)
    appender.setEncoder(encoder(context, "%d{yyyy-MM-dd HH:mm:ss.SSS} [%thread] %-5level %logger{48} - %msg%n"))
    appender.start()
    appender
