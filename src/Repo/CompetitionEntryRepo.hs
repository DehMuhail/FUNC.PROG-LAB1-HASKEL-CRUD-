{-# LANGUAGE OverloadedStrings #-}
module Repo.CompetitionEntryRepo
  ( fetchAll
  , fetchById
  , insertOne
  , updateOne
  , deleteById
  , fetchAllView
  ) where

import Database.MySQL.Simple
import Domain.CompetitionEntry (CompetitionEntryRow)
import Domain.CompetitionEntryView (CompetitionEntryViewRow)
import Data.Int (Int64)

fetchAll :: Connection -> IO [CompetitionEntryRow]
fetchAll conn =
  query_ conn
    "SELECT entry_id, competition_id, person_id, role_in, result_text \
    \FROM competition_entries ORDER BY competition_id, entry_id"

fetchAllView :: Connection -> IO [CompetitionEntryViewRow]
fetchAllView conn =
  query_ conn
    "SELECT e.entry_id, c.title, CONCAT(p.first_name,' ',p.last_name) AS person_full, \
    \       e.role_in, e.result_text \
    \FROM competition_entries e \
    \JOIN competitions c ON e.competition_id = c.competition_id \
    \JOIN persons      p ON e.person_id      = p.person_id \
    \ORDER BY c.event_date, c.title, e.entry_id"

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
