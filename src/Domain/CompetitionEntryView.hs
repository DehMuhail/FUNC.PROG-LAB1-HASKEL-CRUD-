module Domain.CompetitionEntryView
  ( CompetitionEntryViewRow
  ) where

-- (entry_id, competition_title, person_fullname, role_in, result_text?)
type CompetitionEntryViewRow = (Int, String, String, String, Maybe String)
