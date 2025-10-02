{-# LANGUAGE OverloadedStrings #-}
module CLI.SectionCLI
  ( sectionsScreen
  ) where

import Database.MySQL.Simple (Connection)
import qualified Repo.SectionRepo as R
import Domain.Section (SectionRow)
import Core.Validation
  ( hr
  , repeatUntil
  , readIntPositive
  , validateTextLen
  , validateOptionalTextLen
  )

import Control.Exception (try, SomeException, displayException)
import Data.Int (Int64)  -- 👈 для сигнатур try

printRow :: SectionRow -> IO ()
printRow (sid, name, mdesc) =
  putStrLn $ show sid ++ " | " ++ name ++ " | " ++ maybe "" id mdesc

list :: Connection -> IO ()
list conn = do
  rows <- R.fetchAll conn
  putStrLn ""
  putStrLn "section_id | name                       | description"
  hr
  if null rows then putStrLn "(empty)" else mapM_ printRow rows

add :: Connection -> IO ()
add conn = do
  putStrLn ""
  putStrLn "=== ADD SECTION ==="
  name <- repeatUntil "Enter section name (1–120):" (validateTextLen 120)
  mdesc <- repeatUntil "Enter description (optional, up to 500; leave empty to skip):"
                       (validateOptionalTextLen 500)
  eres <- try (R.insertOne conn name mdesc) :: IO (Either SomeException Int64)
  case eres of
    Right n -> putStrLn $ "✅ Rows added: " ++ show n
    Left  e -> putStrLn $ "⛔ Insert failed: " ++ displayException e

upd :: Connection -> IO ()
upd conn = do
  putStrLn ""
  putStrLn "=== UPDATE SECTION (name, description) ==="
  sid <- repeatUntil "Enter section_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn sid
  case mrow of
    Nothing -> putStrLn "⚠️  No section with such ID."
    Just (_sid, oldName, oldDesc) -> do
      putStrLn $ "Current: name=" ++ oldName ++ ", description=" ++ maybe "" id oldDesc
      name <- repeatUntil ("New name (was: " ++ oldName ++ ", 1–120):") (validateTextLen 120)
      mdesc <- repeatUntil ("New description (optional, up to 500; was: " ++ maybe "" id oldDesc ++ "):")
                           (validateOptionalTextLen 500)
      eres <- try (R.updateOne conn sid name mdesc) :: IO (Either SomeException Int64)
      case eres of
        Right n -> putStrLn $ "✅ Rows updated: " ++ show n
        Left  e -> putStrLn $ "⛔ Update failed: " ++ displayException e

del :: Connection -> IO ()
del conn = do
  putStrLn ""
  putStrLn "=== DELETE SECTION ==="
  sid <- repeatUntil "Enter section_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn sid
  case mrow of
    Nothing    -> putStrLn "⚠️  No section with such ID."
    Just row -> do
      putStrLn "About to delete:"
      printRow row
      putStrLn "Type YES to confirm deletion. Any other input = cancel."
      putStr "> "
      ok <- getLine
      if ok == "YES"
        then do
          eres <- try (R.deleteById conn sid) :: IO (Either SomeException Int64)
          case eres of
            Right n -> putStrLn $ "✅ Rows deleted: " ++ show n
            Left  e -> putStrLn $ "⛔ Delete failed: " ++ displayException e
        else putStrLn "Cancelled."

sectionsScreen :: Connection -> IO ()
sectionsScreen conn = loop
  where
    loop = do
      putStrLn ""
      putStrLn "=== Console CRUD for sections ==="
      putStrLn "  1) Show all sections"
      putStrLn "  2) Add section"
      putStrLn "  3) Update section (name, description)"
      putStrLn "  4) Delete section"
      putStrLn "  5) Back"
      putStr   "Choose (1-5): "
      ch <- getLine
      case ch of
        "1" -> list conn >> loop
        "2" -> add  conn >> loop
        "3" -> upd  conn >> loop
        "4" -> del  conn >> loop
        "5" -> pure ()
        _   -> putStrLn "Unknown option. Please enter 1-5." >> loop
