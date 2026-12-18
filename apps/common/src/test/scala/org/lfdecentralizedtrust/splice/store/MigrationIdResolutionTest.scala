// Copyright (c) 2024 Digital Asset (Switzerland) GmbH and/or its affiliates. All rights reserved.
// SPDX-License-Identifier: Apache-2.0

package org.lfdecentralizedtrust.splice.store

import cats.data.NonEmptyList
import com.digitalasset.canton.data.CantonTimestamp
import org.lfdecentralizedtrust.splice.util.DomainRecordTimeRange
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class MigrationIdResolutionTest extends AnyWordSpec with Matchers {
  import MigrationIdResolution.*

  private def time(seconds: Long): CantonTimestamp = CantonTimestamp.Epoch.plusSeconds(seconds)

  private def range(min: Long, max: Long): DomainRecordTimeRange =
    DomainRecordTimeRange(time(min), time(max))

  "resolveMigrationIdForAfter" should {
    val disjoint = Map(2L -> range(30, 40), 1L -> range(10, 20))

    "return NotFound for empty history" in {
      resolveMigrationIdForAfter(Map.empty, time(15)) shouldBe NotFound
    }

    "resolve a cursor in the only migration" in {
      resolveMigrationIdForAfter(Map(7L -> range(10, 20)), time(15)) shouldBe Unique(7L)
    }

    Seq[(String, Long, MigrationIdResolution)](
      ("before the first minimum", 9L, Unique(1L)),
      ("at an exact minimum", 10L, Unique(1L)),
      ("inside a range", 35L, Unique(2L)),
      ("at an exact maximum", 20L, Unique(1L)),
      ("in a gap between migrations", 25L, Unique(2L)),
      ("after the last maximum", 41L, NotFound),
    ).foreach { case (position, seconds, expected) =>
      s"resolve a cursor $position" in {
        resolveMigrationIdForAfter(disjoint, time(seconds)) shouldBe expected
      }
    }

    "report all overlapping migrations in migration ID order" in {
      val overlapping = Map(5L -> range(10, 30), 1L -> range(20, 40), 3L -> range(25, 50))
      resolveMigrationIdForAfter(overlapping, time(27)) shouldBe Ambiguous(
        NonEmptyList.of(1L, 3L, 5L)
      )
    }

    "report ambiguity at a shared boundary" in {
      val touching = Map(1L -> range(10, 20), 2L -> range(20, 30))
      resolveMigrationIdForAfter(touching, time(20)) shouldBe Ambiguous(NonEmptyList.of(1L, 2L))
    }
  }
}
