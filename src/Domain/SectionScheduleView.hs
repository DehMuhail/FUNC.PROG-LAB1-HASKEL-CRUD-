module Domain.SectionScheduleView
  ( SectionScheduleViewRow
  ) where

import Data.Time.LocalTime (TimeOfDay)

-- (session_id, section_name, venue_name, dow, start_time, end_time)
type SectionScheduleViewRow = (Int, String, String, String, TimeOfDay, TimeOfDay)
