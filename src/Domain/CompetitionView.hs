module Domain.CompetitionView
  ( CompetitionViewRow
  ) where

import Data.Time (Day)

-- (competition_id, title, event_date, venue_name, description?)
type CompetitionViewRow = (Int, String, Day, String, Maybe String)
