{-# LANGUAGE OverloadedStrings #-}
module Repo.SectionRepo
  ( fetchAll
  ) where

import Database.MySQL.Simple
import Domain.Section (SectionRow)

fetchAll :: Connection -> IO [SectionRow]
fetchAll conn =
  query_ conn
    "SELECT section_id, name FROM sections ORDER BY section_id"
