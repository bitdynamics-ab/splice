// Copyright (c) 2024 Digital Asset (Switzerland) GmbH and/or its affiliates. All rights reserved.
// SPDX-License-Identifier: Apache-2.0

package org.lfdecentralizedtrust.splice.store.db

import com.digitalasset.canton.data.CantonTimestamp
import slick.jdbc.canton.ActionBasedSQLInterpolation.Implicits.actionBasedSQLInterpolationCanton
import slick.jdbc.canton.SQLActionBuilder

object MigrationRecordTimeQueries {
  // Seek to each distinct migration so a range lookup never scans the full history.
  def ranges(table: String, historyId: Long, includeImportUpdates: Boolean): SQLActionBuilder = {
    val comparison = if (includeImportUpdates) ">=" else ">"
    sql"""
      with recursive migrations as (
        (select migration_id from #$table where history_id = $historyId order by migration_id limit 1)
        union all
        select (
          select migration_id from #$table
          where history_id = $historyId and migration_id > migrations.migration_id
          order by migration_id limit 1
        )
        from migrations where migration_id is not null
      )
      select migration_id, min_record_time, max_record_time
      from migrations
      cross join lateral (
        select min(record_time) as min_record_time, max(record_time) as max_record_time
        from #$table
        where history_id = $historyId and migration_id = migrations.migration_id
          and record_time #$comparison ${CantonTimestamp.MinValue}
      ) time_range
      where min_record_time is not null
    """
  }
}
