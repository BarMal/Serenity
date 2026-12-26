package com.serenity.testkit

import cats.effect.{IO, Resource}

/** Part 1 of #3133's move to owned state managers: the perf builders still run from object-level lazy values with no
  * owner to release them, so they keep the behaviour they had before -- allocated, never released -- until part 2 gives
  * each one an owner and deletes this object along with its `architectureCheck` allowance.
  */
private[serenity] object PerfAllocation:
  def unowned[A](resource: Resource[IO, A]): IO[A] = resource.allocated.map(_._1)
