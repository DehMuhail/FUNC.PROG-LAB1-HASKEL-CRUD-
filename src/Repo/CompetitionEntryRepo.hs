{-# LANGUAGE OverloadedStrings #-}
module Repo.CompetitionEntryRepo
  ( fetchAll
  , fetchById
  , insertOne
  , updateOne
  , deleteById
  ) where

import Database.MySQL.Simple
import Domain.CompetitionEntry (CompetitionEntryRow)
import Data.Int (Int64)

fetchAll :: Connection -> IO [CompetitionEntryRow]
fetchAll conn =
  query_ conn
    "SELECT entry_id, competition_id, person_id, role_in, result_text \
    \FROM competition_entries ORDER BY competition_id, entry_id"

fetchById :: Connection -> Int -> IO (Maybe CompetitionEntryRow)
fetchById conn eid = do
  rows <- query conn
                "SELECT entry_id, competition_id, person_id, role_in, result_text \
                \FROM competition_entries WHERE entry_id = ?"
                (Only eid) :: IO [CompetitionEntryRow]
  pure $ case rows of
    []    -> Nothing
    (x:_) -> Just x

insertOne :: Connection -> Int -> Int -> String -> Maybe String -> IO Int64
insertOne conn cid pid roleIn mres =
  execute conn
    "INSERT INTO competition_entries (competition_id, person_id, role_in, result_text) \
    \VALUES (?,?,?,?)"
    (cid, pid, roleIn, mres)

updateOne :: Connection -> Int -> Int -> Int -> String -> Maybe String -> IO Int64
updateOne conn entryId cid pid roleIn mres =
  execute conn
    "UPDATE competition_entries \
    \SET competition_id = ?, person_id = ?, role_in = ?, result_text = ? \
    \WHERE entry_id = ?"
    (cid, pid, roleIn, mres, entryId)

deleteById :: Connection -> Int -> IO Int64
deleteById conn eid =
  execute conn "DELETE FROM competition_entries WHERE entry_id = ?" (Only eid)
