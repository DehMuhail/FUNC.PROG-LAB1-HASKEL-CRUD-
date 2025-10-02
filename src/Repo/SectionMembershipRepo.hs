{-# LANGUAGE OverloadedStrings #-}
module Repo.SectionMemberShipRepo
  ( fetchAll
  , fetchById
  , insertOne
  , updateOne
  , deleteById
  , fetchAllView
  ) where

import Database.MySQL.Simple
import Domain.SectionMemberShip      (SectionMemberShipRow)
import Domain.SectionMemberShipView  (SectionMemberShipViewRow)
import Data.Int (Int64)


fetchAll :: Connection -> IO [SectionMemberShipRow]
fetchAll conn =
  query_ conn
    "SELECT membership_id, person_id, section_id, status \
    \FROM section_membership ORDER BY membership_id"


fetchAllView :: Connection -> IO [SectionMemberShipViewRow]
fetchAllView conn =
  query_ conn
    "SELECT m.membership_id, \
    \       CONCAT(p.first_name,' ',p.last_name) AS person_full, \
    \       s.name AS section_name, \
    \       m.status \
    \FROM section_membership m \
    \JOIN persons  p ON m.person_id  = p.person_id \
    \JOIN sections s ON m.section_id = s.section_id \
    \ORDER BY s.name, p.last_name, p.first_name, m.membership_id"

fetchById :: Connection -> Int -> IO (Maybe SectionMemberShipRow)
fetchById conn mid = do
  rows <- query conn
                "SELECT membership_id, person_id, section_id, status \
                \FROM section_membership WHERE membership_id = ?"
                (Only mid) :: IO [SectionMemberShipRow]
  pure $ case rows of
    []    -> Nothing
    (x:_) -> Just x

insertOne :: Connection -> Int -> Int -> String -> IO Int64
insertOne conn personId sectionId status =
  execute conn
    "INSERT INTO section_membership (person_id, section_id, status) VALUES (?,?,?)"
    (personId, sectionId, status)

updateOne :: Connection -> Int -> Int -> Int -> String -> IO Int64
updateOne conn membershipId personId sectionId status =
  execute conn
    "UPDATE section_membership \
    \SET person_id = ?, section_id = ?, status = ? \
    \WHERE membership_id = ?"
    (personId, sectionId, status, membershipId)

deleteById :: Connection -> Int -> IO Int64
deleteById conn mid =
  execute conn "DELETE FROM section_membership WHERE membership_id = ?" (Only mid)
