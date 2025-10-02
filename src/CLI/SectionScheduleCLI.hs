{-# LANGUAGE OverloadedStrings #-}
module CLI.SectionScheduleCLI
  ( sectionScheduleScreen
  ) where

import Database.MySQL.Simple (Connection)
import qualified Repo.SectionScheduleRepo as R
import qualified Repo.SectionRepo as RSec
import qualified Repo.VenueRepo as RV
import Domain.SectionSchedule (SectionScheduleRow)
import Domain.Section (SectionRow)
import Domain.Venue (VenueRow)
import Core.Validation
  ( hr
  , repeatUntil
  , readIntPositive
  , validateDow
  , validateTimeHHMMSS
  )

import Control.Exception (try, SomeException, displayException)
import Data.Int (Int64)
import Data.Time.LocalTime (TimeOfDay)

printRow :: SectionScheduleRow -> IO ()
printRow (sid, secId, venId, dow, st, en) =
  putStrLn $ show sid ++ " | section_id=" ++ show secId ++ " | venue_id=" ++ show venId
         ++ " | " ++ dow ++ " | " ++ show st ++ " - " ++ show en

list :: Connection -> IO ()
list conn = do
  rows <- R.fetchAll conn
  putStrLn ""
  putStrLn "session_id | section_id | venue_id | DOW | start_time - end_time"
  hr
  if null rows then putStrLn "(empty)" else mapM_ printRow rows

listSectionsHint :: Connection -> IO ()
listSectionsHint conn = do
  ss <- RSec.fetchAll conn
  putStrLn "Available sections (id | name):"
  hr
  mapM_ (\(i,n,_) -> putStrLn (show i ++ " | " ++ n)) ss
  hr

listVenuesHint :: Connection -> IO ()
listVenuesHint conn = do
  vs <- RV.fetchAll conn
  putStrLn "Available venues (id | name):"
  hr
  mapM_ (\(i,n,_) -> putStrLn (show i ++ " | " ++ n)) vs
  hr

add :: Connection -> IO ()
add conn = do
  putStrLn ""
  putStrLn "=== ADD SECTION SCHEDULE ==="
  listSectionsHint conn
  secId <- repeatUntil "Enter section_id (positive integer):" readIntPositive
  listVenuesHint conn
  venId <- repeatUntil "Enter venue_id (positive integer):" readIntPositive
  dow   <- repeatUntil "Enter DOW (MO/TU/WE/TH/FR/SA/SU):" validateDow
  st    <- repeatUntil "Enter start_time (HH:MM:SS):" validateTimeHHMMSS
  en    <- repeatUntil "Enter end_time (HH:MM:SS):"   validateTimeHHMMSS
  eres <- try (R.insertOne conn secId venId dow st en) :: IO (Either SomeException Int64)
  case eres of
    Right n -> putStrLn $ "✅ Rows added: " ++ show n
    Left  e -> putStrLn $ "⛔ Insert failed: " ++ displayException e

upd :: Connection -> IO ()
upd conn = do
  putStrLn ""
  putStrLn "=== UPDATE SECTION SCHEDULE ==="
  sessionId <- repeatUntil "Enter session_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn sessionId
  case mrow of
    Nothing -> putStrLn "⚠️  No session with such ID."
    Just (_sid, oldSec, oldVen, oldDow, oldSt, oldEn) -> do
      putStrLn $ "Current: section_id=" ++ show oldSec
      putStrLn $ "         venue_id="   ++ show oldVen
      putStrLn $ "         DOW="        ++ oldDow
      putStrLn $ "         time="       ++ show oldSt ++ " - " ++ show oldEn
      listSectionsHint conn
      secId <- repeatUntil ("New section_id (was " ++ show oldSec ++ "):") readIntPositive
      listVenuesHint conn
      venId <- repeatUntil ("New venue_id   (was " ++ show oldVen ++ "):") readIntPositive
      dow   <- repeatUntil ("New DOW        (was " ++ oldDow ++ "):") validateDow
      st    <- repeatUntil ("New start_time (was " ++ show oldSt ++ "):") validateTimeHHMMSS
      en    <- repeatUntil ("New end_time   (was " ++ show oldEn ++ "):") validateTimeHHMMSS
      eres <- try (R.updateOne conn sessionId secId venId dow st en) :: IO (Either SomeException Int64)
      case eres of
        Right n -> putStrLn $ "✅ Rows updated: " ++ show n
        Left  e -> putStrLn $ "⛔ Update failed: " ++ displayException e

del :: Connection -> IO ()
del conn = do
  putStrLn ""
  putStrLn "=== DELETE SECTION SCHEDULE ==="
  sessionId <- repeatUntil "Enter session_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn sessionId
  case mrow of
    Nothing -> putStrLn "⚠️  No session with such ID."
    Just row -> do
      putStrLn "About to delete:"
      printRow row
      putStrLn "Type YES to confirm deletion. Any other input = cancel."
      putStr "> "
      ok <- getLine
      if ok == "YES"
        then do
          eres <- try (R.deleteById conn sessionId) :: IO (Either SomeException Int64)
          case eres of
            Right n -> putStrLn $ "✅ Rows deleted: " ++ show n
            Left  e -> putStrLn $ "⛔ Delete failed: " ++ displayException e
        else putStrLn "Cancelled."

sectionScheduleScreen :: Connection -> IO ()
sectionScheduleScreen conn = loop
  where
    loop = do
      putStrLn ""
      putStrLn "=== Console CRUD for section_schedule ==="
      putStrLn "  1) Show all sessions"
      putStrLn "  2) Add session"
      putStrLn "  3) Update session"
      putStrLn "  4) Delete session"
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
