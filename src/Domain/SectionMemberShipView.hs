module Domain.SectionMemberShipView
  ( SectionMemberShipViewRow
  ) where

-- (membership_id, person_fullname, section_name, status)
type SectionMemberShipViewRow = (Int, String, String, String)
