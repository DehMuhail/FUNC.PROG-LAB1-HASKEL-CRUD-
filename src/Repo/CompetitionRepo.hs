{-# LANGUAGE OverloadedStrings #-}
module Repo.CompetitionRepo
  ( fetchAll
  , fetchById
  , insertOne
  , updateOne
  , deleteById
  , fetchAllView
  ) where

import Database.MySQL.Simple
import Domain.Competition (CompetitionRow)
import Domain.CompetitionView (CompetitionViewRow)
import Data.Int (Int64)
import Data.Time (Day)

fetchAll :: Connection -> IO [CompetitionRow]
fetchAll conn =
  query_ conn
    "SELECT competition_id, title, event_date, venue_id, description \
    \FROM competitions ORDER BY event_date, competition_id"

fetchAllView :: Connection -> IO [CompetitionViewRow]
fetchAllView conn =
  query_ conn
    "SELECT c.competition_id, c.title, c.event_date, v.name AS venue_name, c.description \
    \FROM competitions c \
    \JOIN venues v ON c.venue_id = v.venue_id \
    \ORDER BY c.event_date, c.competition_id"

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
insertOne conn title eventDate venueId mdesc =
  execute conn
    "INSERT INTO competitions (title, event_date, venue_id, description) VALUES (?,?,?,?)"
    (title, eventDate, venueId, mdesc)

updateOne :: Connection -> Int -> String -> Day -> Int -> Maybe String -> IO Int64
updateOne conn cid title eventDate venueId mdesc =
  execute conn
    "UPDATE competitions SET title = ?, event_date = ?, venue_id = ?, description = ? \
    \WHERE competition_id = ?"
    (title, eventDate, venueId, mdesc, cid)

deleteById :: Connection -> Int -> IO Int64
deleteById conn cid =
  execute conn "DELETE FROM competitions WHERE competition_id = ?" (Only cid)
