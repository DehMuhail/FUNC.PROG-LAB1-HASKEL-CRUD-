module Domain.SectionMemberShip
  ( SectionMemberShipRow
  ) where

-- (membership_id, person_id, section_id, status)
type SectionMemberShipRow = (Int, Int, Int, String)
