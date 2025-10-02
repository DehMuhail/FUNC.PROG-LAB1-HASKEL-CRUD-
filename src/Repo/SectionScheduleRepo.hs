{-# LANGUAGE OverloadedStrings #-}
module Repo.SectionScheduleRepo
  ( fetchAll
  , fetchById
  , insertOne
  , updateOne
  , deleteById
  ) where

import Database.MySQL.Simple
import Domain.SectionSchedule (SectionScheduleRow)
import Data.Int (Int64)
import Data.Time.LocalTime (TimeOfDay)  

fetchAll :: Connection -> IO [SectionScheduleRow]
fetchAll conn =
  query_ conn
    "SELECT session_id, section_id, venue_id, dow, start_time, end_time \
    \FROM section_schedule ORDER BY section_id, dow, start_time, session_id"

fetchById :: Connection -> Int -> IO (Maybe SectionScheduleRow)
fetchById conn sid = do
  rows <- query conn
                "SELECT session_id, section_id, venue_id, dow, start_time, end_time \
                \FROM section_schedule WHERE session_id = ?"
                (Only sid) :: IO [SectionScheduleRow]
  pure $ case rows of
    []    -> Nothing
    (x:_) -> Just x

insertOne :: Connection -> Int -> Int -> String -> TimeOfDay -> TimeOfDay -> IO Int64
insertOne conn sectionId venueId dow startT endT =
  execute conn
    "INSERT INTO section_schedule (section_id, venue_id, dow, start_time, end_time) \
    \VALUES (?,?,?,?,?)"
    (sectionId, venueId, dow, startT, endT)

updateOne :: Connection -> Int -> Int -> Int -> String -> TimeOfDay -> TimeOfDay -> IO Int64
updateOne conn sessionId sectionId venueId dow startT endT =
  execute conn
    "UPDATE section_schedule \
    \SET section_id = ?, venue_id = ?, dow = ?, start_time = ?, end_time = ? \
    \WHERE session_id = ?"
    (sectionId, venueId, dow, startT, endT, sessionId)

deleteById :: Connection -> Int -> IO Int64
deleteById conn sid =
  execute conn "DELETE FROM section_schedule WHERE session_id = ?" (Only sid)
