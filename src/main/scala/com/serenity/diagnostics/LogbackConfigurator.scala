package com.serenity.diagnostics

import ch.qos.logback.classic.LoggerContext
import ch.qos.logback.classic.spi.Configurator
import ch.qos.logback.core.spi.ContextAwareBase

final class LogbackConfigurator extends ContextAwareBase with Configurator:

  override def configure(context: LoggerContext): Configurator.ExecutionStatus =
    Configurator.ExecutionStatus.INVOKE_NEXT_IF_ANY

object LogbackConfigurator:

  def stepsAside(namedFile: Option[String], testConfiguration: Boolean): Boolean = false
