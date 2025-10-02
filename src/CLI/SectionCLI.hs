{-# LANGUAGE OverloadedStrings #-}
module CLI.SectionCLI
  ( sectionsScreen
  ) where

import Database.MySQL.Simple (Connection)
import qualified Repo.SectionRepo as R
import Domain.Section (SectionRow)
import Core.Validation (hr)

printRow :: SectionRow -> IO ()
printRow (sid, name) = putStrLn $ show sid ++ " | " ++ name

list :: Connection -> IO ()
list conn = do
  rows <- R.fetchAll conn
  putStrLn ""
  putStrLn "section_id | name"
  hr
  if null rows then putStrLn "(empty)" else mapM_ printRow rows

sectionsScreen :: Connection -> IO ()
sectionsScreen conn = loop
  where
    loop = do
      putStrLn ""
      putStrLn "=== Console CRUD for sections ==="
      putStrLn "  1) Show all sections"
      putStrLn "  2) Back"
      putStr   "Choose (1-2): "
      ch <- getLine
      case ch of
        "1" -> list conn >> loop
        "2" -> pure ()
        _   -> putStrLn "Unknown option. Please enter 1-2." >> loop
