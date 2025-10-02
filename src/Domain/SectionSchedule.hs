module Domain.SectionSchedule
  ( SectionScheduleRow
  ) where

import Data.Time.LocalTime (TimeOfDay)

-- (session_id, section_id, venue_id, dow, start_time, end_time)
type SectionScheduleRow = (Int, Int, Int, String, TimeOfDay, TimeOfDay)
