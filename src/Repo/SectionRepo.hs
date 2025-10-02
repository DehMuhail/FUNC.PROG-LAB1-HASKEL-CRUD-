{-# LANGUAGE OverloadedStrings #-}
module Repo.SectionRepo
  ( fetchAll
  , fetchById
  , insertOne
  , updateOne
  , deleteById
  ) where

import Database.MySQL.Simple
import Domain.Section (SectionRow)
import Data.Int (Int64)

fetchAll :: Connection -> IO [SectionRow]
fetchAll conn =
  query_ conn
    "SELECT section_id, name, description FROM sections ORDER BY section_id"

fetchById :: Connection -> Int -> IO (Maybe SectionRow)
fetchById conn sid = do
  rows <- query conn
                "SELECT section_id, name, description FROM sections WHERE section_id = ?"
                (Only sid) :: IO [SectionRow]
  pure $ case rows of
    []    -> Nothing
    (x:_) -> Just x

insertOne :: Connection -> String -> Maybe String -> IO Int64
insertOne conn name mdesc =
  execute conn
    "INSERT INTO sections (name, description) VALUES (?,?)"
    (name, mdesc)

updateOne :: Connection -> Int -> String -> Maybe String -> IO Int64
updateOne conn sid name mdesc =
  execute conn
    "UPDATE sections SET name = ?, description = ? WHERE section_id = ?"
    (name, mdesc, sid)

deleteById :: Connection -> Int -> IO Int64
deleteById conn sid =
  execute conn "DELETE FROM sections WHERE section_id = ?" (Only sid)
