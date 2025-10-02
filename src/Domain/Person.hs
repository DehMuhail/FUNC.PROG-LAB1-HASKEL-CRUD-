module Domain.Person
  ( PersonRow
  ) where

-- (person_id, role, first_name, last_name)
type PersonRow = (Int, String, String, String)
