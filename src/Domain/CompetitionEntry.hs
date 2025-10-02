module Domain.CompetitionEntry
  ( CompetitionEntryRow
  ) where

-- (entry_id, competition_id, person_id, role_in, result_text?)
type CompetitionEntryRow = (Int, Int, Int, String, Maybe String)
