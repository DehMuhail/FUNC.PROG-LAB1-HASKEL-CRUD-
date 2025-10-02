{-# LANGUAGE OverloadedStrings #-}
module Repo.VenueRepo
  ( fetchAll
  , fetchById
  , insertOne
  , updateOne
  , deleteById
  ) where

import Database.MySQL.Simple
import Domain.Venue (VenueRow)
import Data.Int (Int64)

fetchAll :: Connection -> IO [VenueRow]
fetchAll conn =
  query_ conn
    "SELECT venue_id, name, location FROM venues ORDER BY venue_id"

fetchById :: Connection -> Int -> IO (Maybe VenueRow)
fetchById conn vid = do
  rows <- query conn
                "SELECT venue_id, name, location FROM venues WHERE venue_id = ?"
                (Only vid) :: IO [VenueRow]
  pure $ case rows of
    []    -> Nothing
    (x:_) -> Just x

insertOne :: Connection -> String -> String -> IO Int64
insertOne conn name loc =
  execute conn
    "INSERT INTO venues (name, location) VALUES (?,?)"
    (name, loc)

updateOne :: Connection -> Int -> String -> String -> IO Int64
updateOne conn vid name loc =
  execute conn
    "UPDATE venues SET name = ?, location = ? WHERE venue_id = ?"
    (name, loc, vid)

deleteById :: Connection -> Int -> IO Int64
deleteById conn vid =
  execute conn "DELETE FROM venues WHERE venue_id = ?" (Only vid)
