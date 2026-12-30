package com.serenity.state.manager

import java.util.concurrent.{CountDownLatch, TimeUnit}

import com.serenity.state.models.AppState
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The next page is laid out while the counting threads are busy: a certificate for each font size zoomed through, or a
  * long document's count, would otherwise keep it waiting (#2618).
  */
class LayoutAheadExecutorSpec extends AnyFlatSpec with Matchers:

  private def runsWhileCountingIsBusy(ahead: (AppState => Unit) => WrapAhead): Boolean =
    val release = new CountDownLatch(1)
    val ran     = new CountDownLatch(1)
    (1 to ScrollCountExecutor.MaxThreads).foreach(_ =>
      ScrollCountExecutor.shared.execute { () =>
        val _ = release.await(30, TimeUnit.SECONDS)
      }
    )
    try
      ahead(_ => ran.countDown()).after(AppState.empty)
      ran.await(10, TimeUnit.SECONDS)
    finally release.countDown()

  "Rows wrapped ahead" should "not wait for the counting threads" in {
    runsWhileCountingIsBusy(WrapAhead.prefetching(_)) shouldBe true
  }

  "A scene laid out ahead" should "not wait for the counting threads" in {
    runsWhileCountingIsBusy(prepare =>
      ScenePrefetch.thenWarming[Unit](
        state =>
          prepare(state)
          None
        ,
        (_, _) => ()
      )
    ) shouldBe true
  }
