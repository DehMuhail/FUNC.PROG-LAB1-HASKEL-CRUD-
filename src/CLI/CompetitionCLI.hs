{-# LANGUAGE OverloadedStrings #-}
module CLI.CompetitionCLI
  ( competitionsScreen
  ) where

import Database.MySQL.Simple (Connection)
import qualified Repo.CompetitionRepo as R
import qualified Repo.VenueRepo       as RV
import Domain.CompetitionView (CompetitionViewRow)
import Core.Validation
  ( hr
  , repeatUntil
  , validateTextLen
  , validateOptionalTextLen
  , validateDateYYYYMMDD
  , readIntPositive
  )

import Control.Exception (try, SomeException, displayException)
import Data.Int (Int64)
import Data.Time (Day)

-- ===== Pretty list via VIEW =====
printViewRow :: CompetitionViewRow -> IO ()
printViewRow (cid, title, d, venueName, mdesc) =
  putStrLn $ show cid ++ " | " ++ title ++ " | " ++ show d
         ++ " | venue=" ++ venueName ++ " | " ++ maybe "" id mdesc

list :: Connection -> IO ()
list conn = do
  rows <- R.fetchAllView conn
  putStrLn ""
  putStrLn "competition_id | title | event_date | venue | description"
  hr
  if null rows then putStrLn "(empty)" else mapM_ printViewRow rows

-- ===== Hints =====
listVenuesHint :: Connection -> IO ()
listVenuesHint conn = do
  vs <- RV.fetchAll conn
  putStrLn "Available venues (id | name):"
  hr
  mapM_ (\(i,n,_loc) -> putStrLn (show i ++ " | " ++ n)) vs
  hr

-- ===== CRUD =====
add :: Connection -> IO ()
add conn = do
  putStrLn ""
  putStrLn "=== ADD COMPETITION ==="
  title <- repeatUntil "Enter title (1–200):" (validateTextLen 200)
  eventDate <- repeatUntil "Enter event_date (YYYY-MM-DD):" validateDateYYYYMMDD
  listVenuesHint conn
  venueId <- repeatUntil "Enter venue_id (positive integer):" readIntPositive
  mdesc <- repeatUntil "Enter description (optional, up to 500; empty to skip):"
                       (validateOptionalTextLen 500)
  eres <- try (R.insertOne conn title eventDate venueId mdesc) :: IO (Either SomeException Int64)
  case eres of
    Right n -> putStrLn $ "✅ Rows added: " ++ show n
    Left  e -> putStrLn $ "⛔ Insert failed: " ++ displayException e

upd :: Connection -> IO ()
upd conn = do
  putStrLn ""
  putStrLn "=== UPDATE COMPETITION ==="
  cid <- repeatUntil "Enter competition_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn cid
  case mrow of
    Nothing -> putStrLn "⚠️  No competition with such ID."
    Just (_cid, oldTitle, oldDate, oldVenueId, oldDesc) -> do
      putStrLn $ "Current:"
      putStrLn $ "  title      = " ++ oldTitle
      putStrLn $ "  event_date = " ++ show oldDate
      putStrLn $ "  venue_id   = " ++ show oldVenueId
      putStrLn $ "  description= " ++ maybe "" id oldDesc
      title <- repeatUntil ("New title (was: " ++ oldTitle ++ ", 1–200):")
                           (validateTextLen 200)
      eventDate <- repeatUntil ("New event_date (was: " ++ show oldDate ++ ", YYYY-MM-DD):")
                               validateDateYYYYMMDD
      listVenuesHint conn
      venueId <- repeatUntil ("New venue_id (was: " ++ show oldVenueId ++ "):")
                             readIntPositive
      mdesc <- repeatUntil "New description (optional, up to 500; empty to skip):"
                           (validateOptionalTextLen 500)
      eres <- try (R.updateOne conn cid title eventDate venueId mdesc)
                :: IO (Either SomeException Int64)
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
    Nothing -> putStrLn "⚠️  No competition with such ID."
    Just (_cid, title, d, venueId, mdesc) -> do
      putStrLn "About to delete:"
      putStrLn $ "  id=" ++ show cid ++ " | title=" ++ title
              ++ " | date=" ++ show d ++ " | venue_id=" ++ show venueId
              ++ " | desc=" ++ maybe "" id mdesc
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

-- ===== Menu =====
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
