module Domain.Competition
  ( CompetitionRow
  ) where

import Data.Time (Day)

-- (competition_id, title, event_date, venue_id, description?)
type CompetitionRow = (Int, String, Day, Int, Maybe String)
