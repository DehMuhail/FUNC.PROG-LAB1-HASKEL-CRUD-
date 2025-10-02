{-# LANGUAGE OverloadedStrings #-}
module Repo.SectionMemberShipRepo
  ( fetchAll
  , fetchById
  , insertOne
  , updateOne
  , deleteById
  ) where

import Database.MySQL.Simple
import Domain.SectionMemberShip (SectionMemberShipRow)
import Data.Int (Int64)

fetchAll :: Connection -> IO [SectionMemberShipRow]
fetchAll conn =
  query_ conn
    "SELECT membership_id, person_id, section_id, status \
    \FROM section_membership ORDER BY membership_id"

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
    "UPDATE section_membership SET person_id = ?, section_id = ?, status = ? \
    \WHERE membership_id = ?"
    (personId, sectionId, status, membershipId)

deleteById :: Connection -> Int -> IO Int64
deleteById conn mid =
  execute conn "DELETE FROM section_membership WHERE membership_id = ?" (Only mid)
