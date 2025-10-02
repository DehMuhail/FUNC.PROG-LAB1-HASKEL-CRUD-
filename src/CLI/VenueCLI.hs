{-# LANGUAGE OverloadedStrings #-}
module CLI.VenueCLI
  ( venuesScreen
  ) where

import Database.MySQL.Simple (Connection)
import qualified Repo.VenueRepo as R
import Domain.Venue (VenueRow)
import Core.Validation
  ( hr
  , repeatUntil
  , readIntPositive
  , validateTextLen
  )

import Control.Exception (try, SomeException, displayException)
import Data.Int (Int64)

printRow :: VenueRow -> IO ()
printRow (vid, name, loc) =
  putStrLn $ show vid ++ " | " ++ name ++ " | " ++ loc

list :: Connection -> IO ()
list conn = do
  rows <- R.fetchAll conn
  putStrLn ""
  putStrLn "venue_id | name                       | location"
  hr
  if null rows then putStrLn "(empty)" else mapM_ printRow rows

add :: Connection -> IO ()
add conn = do
  putStrLn ""
  putStrLn "=== ADD VENUE ==="
  name <- repeatUntil "Enter venue name (1–120):" (validateTextLen 120)
  loc  <- repeatUntil "Enter location (1–200):" (validateTextLen 200)
  eres <- try (R.insertOne conn name loc) :: IO (Either SomeException Int64)
  case eres of
    Right n -> putStrLn $ "✅ Rows added: " ++ show n
    Left  e -> putStrLn $ "⛔ Insert failed: " ++ displayException e

upd :: Connection -> IO ()
upd conn = do
  putStrLn ""
  putStrLn "=== UPDATE VENUE (name, location) ==="
  vid <- repeatUntil "Enter venue_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn vid
  case mrow of
    Nothing -> putStrLn "⚠️  No venue with such ID."
    Just (_vid, oldName, oldLoc) -> do
      putStrLn $ "Current: name=" ++ oldName ++ ", location=" ++ oldLoc
      name <- repeatUntil ("New name (was: " ++ oldName ++ ", 1–120):") (validateTextLen 120)
      loc  <- repeatUntil ("New location (was: " ++ oldLoc ++ ", 1–200):") (validateTextLen 200)
      eres <- try (R.updateOne conn vid name loc) :: IO (Either SomeException Int64)
      case eres of
        Right n -> putStrLn $ "✅ Rows updated: " ++ show n
        Left  e -> putStrLn $ "⛔ Update failed: " ++ displayException e

del :: Connection -> IO ()
del conn = do
  putStrLn ""
  putStrLn "=== DELETE VENUE ==="
  vid <- repeatUntil "Enter venue_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn vid
  case mrow of
    Nothing    -> putStrLn "⚠️  No venue with such ID."
    Just row -> do
      putStrLn "About to delete:"
      printRow row
      putStrLn "Type YES to confirm deletion. Any other input = cancel."
      putStr "> "
      ok <- getLine
      if ok == "YES"
        then do
          eres <- try (R.deleteById conn vid) :: IO (Either SomeException Int64)
          case eres of
            Right n -> putStrLn $ "✅ Rows deleted: " ++ show n
            Left  e -> putStrLn $ "⛔ Delete failed: " ++ displayException e
        else putStrLn "Cancelled."

venuesScreen :: Connection -> IO ()
venuesScreen conn = loop
  where
    loop = do
      putStrLn ""
      putStrLn "=== Console CRUD for venues ==="
      putStrLn "  1) Show all venues"
      putStrLn "  2) Add venue"
      putStrLn "  3) Update venue (name, location)"
      putStrLn "  4) Delete venue"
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
