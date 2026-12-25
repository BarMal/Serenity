package com.serenity.config

import java.nio.file.Files

import scala.jdk.CollectionConverters.*

import cats.effect.unsafe.implicits.global
import ch.qos.logback.classic.Level
import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.core.read.ListAppender
import com.serenity.TestTemp
import com.serenity.testkit.LogbackLoggers
import org.scalatest.BeforeAndAfterEach
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.slf4j.Logger.ROOT_LOGGER_NAME

/** The full load now runs ahead of the launch's log routing, so what it logs must still reach the root appenders, the
  * log file among them. A windowed launch's routing adds nothing to them (`Frontend.guiLogRouting` filters no console),
  * and a terminal launch makes no read ahead, so the root appenders are where the line has to land.
  */
class LaunchConfigReadLogSpec extends AnyFlatSpec with Matchers with BeforeAndAfterEach:

  private val root     = LogbackLoggers.named(ROOT_LOGGER_NAME)
  private val appender = new ListAppender[ILoggingEvent]()

  override def beforeEach(): Unit =
    appender.list.clear()
    appender.start()
    root.addAppender(appender)

  override def afterEach(): Unit =
    root.detachAppender(appender)
    appender.stop()

  "A warning from the read made ahead of the window" should "reach the root appenders that write the log file" in {
    val path = TestTemp.file("serenity-launch-config-log", ".conf")
    Files.writeString(path, "hotkey.launch_read_ahead_probe = [\"ctrl+shift+f11\"]\n")
    LaunchConfigRead.start(path).flatMap(_.loaded).unsafeRunSync()
    val warnings = appender.list.asScala.toList.filter(_.getLevel == Level.WARN).map(_.getFormattedMessage)
    warnings.filter(_.contains("hotkey.launch_read_ahead_probe")) should have size 1
  }
