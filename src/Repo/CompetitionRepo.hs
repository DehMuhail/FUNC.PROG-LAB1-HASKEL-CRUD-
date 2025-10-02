{-# LANGUAGE OverloadedStrings #-}
module Repo.CompetitionRepo
  ( fetchAll
  , fetchById
  , insertOne
  , updateOne
  , deleteById
  ) where

import Database.MySQL.Simple
import Domain.Competition (CompetitionRow)
import Data.Int (Int64)
import Data.Time (Day)

fetchAll :: Connection -> IO [CompetitionRow]
fetchAll conn =
  query_ conn
    "SELECT competition_id, title, event_date, venue_id, description \
    \FROM competitions ORDER BY event_date, competition_id"

fetchById :: Connection -> Int -> IO (Maybe CompetitionRow)
fetchById conn cid = do
  rows <- query conn
                "SELECT competition_id, title, event_date, venue_id, description \
                \FROM competitions WHERE competition_id = ?"
                (Only cid) :: IO [CompetitionRow]
  pure $ case rows of
    []    -> Nothing
    (x:_) -> Just x

insertOne :: Connection -> String -> Day -> Int -> Maybe String -> IO Int64
insertOne conn title date vid mdesc =
  execute conn
    "INSERT INTO competitions (title, event_date, venue_id, description) VALUES (?,?,?,?)"
    (title, date, vid, mdesc)

updateOne :: Connection -> Int -> String -> Day -> Int -> Maybe String -> IO Int64
updateOne conn cid title date vid mdesc =
  execute conn
    "UPDATE competitions SET title = ?, event_date = ?, venue_id = ?, description = ? \
    \WHERE competition_id = ?"
    (title, date, vid, mdesc, cid)

deleteById :: Connection -> Int -> IO Int64
deleteById conn cid =
  execute conn "DELETE FROM competitions WHERE competition_id = ?" (Only cid)
