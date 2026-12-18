// Copyright (c) 2024 Digital Asset (Switzerland) GmbH and/or its affiliates. All rights reserved.
// SPDX-License-Identifier: Apache-2.0

package org.lfdecentralizedtrust.splice.store

import cats.data.NonEmptyList
import com.digitalasset.canton.data.CantonTimestamp
import org.lfdecentralizedtrust.splice.util.DomainRecordTimeRange

sealed trait MigrationIdResolution

object MigrationIdResolution {
  final case class Unique(migrationId: Long) extends MigrationIdResolution
  case object NotFound extends MigrationIdResolution
  final case class Ambiguous(migrationIds: NonEmptyList[Long]) extends MigrationIdResolution

  def resolveMigrationIdForAfter(
      ranges: Map[Long, DomainRecordTimeRange],
      afterRecordTime: CantonTimestamp,
  ): MigrationIdResolution = {
    val containing = ranges.iterator
      .collect {
        case (migrationId, range) if range.min <= afterRecordTime && afterRecordTime <= range.max =>
          migrationId
      }
      .toList
      .sorted
    containing match {
      case first :: second :: rest => Ambiguous(NonEmptyList(first, second :: rest))
      case migrationId :: Nil => Unique(migrationId)
      case Nil =>
        ranges.iterator
          .collect {
            case (migrationId, range) if range.max > afterRecordTime => migrationId
          }
          .minOption
          .fold[MigrationIdResolution](NotFound)(Unique(_))
    }
  }
}
