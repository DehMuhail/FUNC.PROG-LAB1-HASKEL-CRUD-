{-# LANGUAGE OverloadedStrings #-}
module Repo.PersonRepo
  ( fetchAll
  , fetchById
  , insertOne
  , updateNames
  , deleteById
  ) where

import Database.MySQL.Simple
import Domain.Person (PersonRow)
import Data.Int (Int64)         -- ← ДОБАВИЛИ

fetchAll :: Connection -> IO [PersonRow]
fetchAll conn =
  query_ conn
    "SELECT person_id, role, first_name, last_name FROM persons ORDER BY person_id"

fetchById :: Connection -> Int -> IO (Maybe PersonRow)
fetchById conn pid = do
  rows <- query conn
                "SELECT person_id, role, first_name, last_name FROM persons WHERE person_id = ?"
                (Only pid) :: IO [PersonRow]
  pure $ case rows of
    []    -> Nothing
    (x:_) -> Just x

-- ВОЗВРАЩАЕМ Int64, как делает execute
insertOne :: Connection -> String -> String -> String -> IO Int64
insertOne conn role f l =
  execute conn
    "INSERT INTO persons (role, first_name, last_name) VALUES (?,?,?)"
    (role, f, l)

updateNames :: Connection -> Int -> String -> String -> IO Int64
updateNames conn pid f l =
  execute conn
    "UPDATE persons SET first_name = ?, last_name = ? WHERE person_id = ?"
    (f, l, pid)

deleteById :: Connection -> Int -> IO Int64
deleteById conn pid =
  execute conn "DELETE FROM persons WHERE person_id = ?" (Only pid)
