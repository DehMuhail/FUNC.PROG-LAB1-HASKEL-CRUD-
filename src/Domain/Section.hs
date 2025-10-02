module Domain.Section
  ( SectionRow
  ) where

-- (section_id, name, description?)
type SectionRow = (Int, String, Maybe String)
