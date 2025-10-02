{-# LANGUAGE OverloadedStrings #-}
module CLI.CompetitionCLI
  ( competitionsScreen
  ) where

import Database.MySQL.Simple (Connection)
import qualified Repo.CompetitionRepo as R
import qualified Repo.VenueRepo as RV
import Domain.Competition (CompetitionRow)
import Core.Validation
  ( hr
  , repeatUntil
  , readIntPositive
  , validateTextLen
  , validateOptionalTextLen
  , validateDateYYYYMMDD
  )

import Control.Exception (try, SomeException, displayException)
import Data.Int (Int64)

printRow :: CompetitionRow -> IO ()
printRow (cid, title, date, vid, mdesc) =
  putStrLn $ show cid ++ " | " ++ title ++ " | " ++ show date
           ++ " | venue_id=" ++ show vid ++ " | " ++ maybe "" id mdesc

list :: Connection -> IO ()
list conn = do
  rows <- R.fetchAll conn
  putStrLn ""
  putStrLn "competition_id | title | event_date | venue_id | description"
  hr
  if null rows then putStrLn "(empty)" else mapM_ printRow rows

listVenuesHint :: Connection -> IO ()
listVenuesHint conn = do
  vs <- RV.fetchAll conn
  putStrLn "Available venues (id | name):"
  hr
  mapM_ (\(vid, name, _loc) -> putStrLn (show vid ++ " | " ++ name)) vs
  hr

add :: Connection -> IO ()
add conn = do
  putStrLn ""
  putStrLn "=== ADD COMPETITION ==="
  title <- repeatUntil "Enter title (1–200):" (validateTextLen 200)
  date  <- repeatUntil "Enter event_date (YYYY-MM-DD):" validateDateYYYYMMDD
  listVenuesHint conn
  vid   <- repeatUntil "Enter venue_id (positive integer):" readIntPositive
  mdesc <- repeatUntil "Enter description (optional, up to 500; empty to skip):"
                       (validateOptionalTextLen 500)
  eres <- try (R.insertOne conn title date vid mdesc) :: IO (Either SomeException Int64)
  case eres of
    Right n -> putStrLn $ "✅ Rows added: " ++ show n
    Left  e -> putStrLn $ "⛔ Insert failed: " ++ displayException e

upd :: Connection -> IO ()
upd conn = do
  putStrLn ""
  putStrLn "=== UPDATE COMPETITION (title, date, venue_id, description) ==="
  cid <- repeatUntil "Enter competition_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn cid
  case mrow of
    Nothing -> putStrLn "⚠️  No competition with such ID."
    Just (_cid, oldTitle, oldDate, oldVid, oldDesc) -> do
      putStrLn $ "Current: title=" ++ oldTitle
      putStrLn $ "         date="  ++ show oldDate
      putStrLn $ "         venue_id=" ++ show oldVid
      putStrLn $ "         description=" ++ maybe "" id oldDesc
      title <- repeatUntil ("New title (was: " ++ oldTitle ++ ", 1–200):") (validateTextLen 200)
      date  <- repeatUntil ("New date (YYYY-MM-DD, was: " ++ show oldDate ++ "):") validateDateYYYYMMDD
      listVenuesHint conn
      vid   <- repeatUntil ("New venue_id (was: " ++ show oldVid ++ "):") readIntPositive
      mdesc <- repeatUntil ("New description (optional, up to 500; was shown above):")
                           (validateOptionalTextLen 500)
      eres <- try (R.updateOne conn cid title date vid mdesc) :: IO (Either SomeException Int64)
      case eres of
        Right n -> putStrLn $ "✅ Rows updated: " ++ show n
        Left  e -> putStrLn $ "⛔ Update failed: " ++ displayException e

del :: Connection -> IO ()
del conn = do
  putStrLn ""
  putStrLn "=== DELETE COMPETITION ==="
  cid <- repeatUntil "Enter competition_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn cid
  case mrow of
    Nothing    -> putStrLn "⚠️  No competition with such ID."
    Just row -> do
      putStrLn "About to delete:"
      printRow row
      putStrLn "Type YES to confirm deletion. Any other input = cancel."
      putStr "> "
      ok <- getLine
      if ok == "YES"
        then do
          eres <- try (R.deleteById conn cid) :: IO (Either SomeException Int64)
          case eres of
            Right n -> putStrLn $ "✅ Rows deleted: " ++ show n
            Left  e -> putStrLn $ "⛔ Delete failed: " ++ displayException e
        else putStrLn "Cancelled."

competitionsScreen :: Connection -> IO ()
competitionsScreen conn = loop
  where
    loop = do
      putStrLn ""
      putStrLn "=== Console CRUD for competitions ==="
      putStrLn "  1) Show all competitions"
      putStrLn "  2) Add competition"
      putStrLn "  3) Update competition"
      putStrLn "  4) Delete competition"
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
