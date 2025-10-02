{-# LANGUAGE OverloadedStrings #-}
module Repo.SectionScheduleRepo
  ( fetchAll
  , fetchById
  , insertOne
  , updateOne
  , deleteById
  , fetchAllView
  ) where

import Database.MySQL.Simple
import Domain.SectionSchedule (SectionScheduleRow)
import Domain.SectionScheduleView (SectionScheduleViewRow)
import Data.Int (Int64)
import Data.Time.LocalTime (TimeOfDay)

fetchAll :: Connection -> IO [SectionScheduleRow]
fetchAll conn =
  query_ conn
    "SELECT session_id, section_id, venue_id, dow, start_time, end_time \
    \FROM section_schedule ORDER BY section_id, dow, start_time, session_id"

fetchAllView :: Connection -> IO [SectionScheduleViewRow]
fetchAllView conn =
  query_ conn
    "SELECT sc.session_id, sec.name AS section_name, v.name AS venue_name, \
    \       sc.dow, sc.start_time, sc.end_time \
    \FROM section_schedule sc \
    \JOIN sections sec ON sc.section_id = sec.section_id \
    \JOIN venues   v   ON sc.venue_id   = v.venue_id \
    \ORDER BY sec.name, sc.dow, sc.start_time, sc.session_id"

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
