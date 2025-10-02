{-# LANGUAGE OverloadedStrings #-}
module CLI.CompetitionEntryCLI
  ( competitionEntriesScreen
  ) where

import Database.MySQL.Simple (Connection)
import qualified Repo.CompetitionEntryRepo as R
import qualified Repo.CompetitionRepo as RC
import qualified Repo.PersonRepo as RP
import Domain.CompetitionEntry (CompetitionEntryRow)
import Domain.Competition (CompetitionRow)
import Domain.Person (PersonRow)
import Core.Validation
  ( hr
  , repeatUntil
  , readIntPositive
  , validateRoleIn
  , validateOptionalTextLen
  )

import Control.Exception (try, SomeException, displayException)
import Data.Int (Int64)

printRow :: CompetitionEntryRow -> IO ()
printRow (eid, cid, pid, roleIn, mres) =
  putStrLn $ show eid ++ " | competition_id=" ++ show cid
         ++ " | person_id=" ++ show pid ++ " | role=" ++ roleIn
         ++ " | result=" ++ maybe "" id mres

list :: Connection -> IO ()
list conn = do
  rows <- R.fetchAll conn
  putStrLn ""
  putStrLn "entry_id | competition_id | person_id | role | result"
  hr
  if null rows then putStrLn "(empty)" else mapM_ printRow rows

listCompetitionsHint :: Connection -> IO ()
listCompetitionsHint conn = do
  cs <- RC.fetchAll conn
  putStrLn "Available competitions (id | title | date):"
  hr
  mapM_ (\(cid, title, d, _, _) -> putStrLn (show cid ++ " | " ++ title ++ " | " ++ show d)) cs
  hr

listPersonsHint :: Connection -> IO ()
listPersonsHint conn = do
  ps <- RP.fetchAll conn
  putStrLn "Available persons (id | first last):"
  hr
  mapM_ (\(i, _role, f, l) -> putStrLn (show i ++ " | " ++ f ++ " " ++ l)) ps
  hr

add :: Connection -> IO ()
add conn = do
  putStrLn ""
  putStrLn "=== ADD COMPETITION ENTRY ==="
  listCompetitionsHint conn
  cid <- repeatUntil "Enter competition_id (positive integer):" readIntPositive
  listPersonsHint conn
  pid <- repeatUntil "Enter person_id (positive integer):" readIntPositive
  roleIn <- repeatUntil "Enter role (athlete/coach/judge):" validateRoleIn
  mres   <- repeatUntil "Enter result text (optional, up to 200; empty to skip):"
                        (validateOptionalTextLen 200)
  eres <- try (R.insertOne conn cid pid roleIn mres) :: IO (Either SomeException Int64)
  case eres of
    Right n -> putStrLn $ "✅ Rows added: " ++ show n
    Left  e -> putStrLn $ "⛔ Insert failed: " ++ displayException e

upd :: Connection -> IO ()
upd conn = do
  putStrLn ""
  putStrLn "=== UPDATE COMPETITION ENTRY ==="
  eid <- repeatUntil "Enter entry_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn eid
  case mrow of
    Nothing -> putStrLn "⚠️  No entry with such ID."
    Just (_eid, oldCid, oldPid, oldRole, oldRes) -> do
      putStrLn $ "Current: competition_id=" ++ show oldCid
      putStrLn $ "         person_id="      ++ show oldPid
      putStrLn $ "         role="           ++ oldRole
      putStrLn $ "         result="         ++ maybe "" id oldRes
      listCompetitionsHint conn
      cid <- repeatUntil ("New competition_id (was " ++ show oldCid ++ "):") readIntPositive
      listPersonsHint conn
      pid <- repeatUntil ("New person_id      (was " ++ show oldPid ++ "):") readIntPositive
      roleIn <- repeatUntil ("New role          (was " ++ oldRole ++ "):") validateRoleIn
      mres   <- repeatUntil ("New result (optional, up to 200; was shown above):")
                            (validateOptionalTextLen 200)
      eres <- try (R.updateOne conn eid cid pid roleIn mres) :: IO (Either SomeException Int64)
      case eres of
        Right n -> putStrLn $ "✅ Rows updated: " ++ show n
        Left  e -> putStrLn $ "⛔ Update failed: " ++ displayException e

del :: Connection -> IO ()
del conn = do
  putStrLn ""
  putStrLn "=== DELETE COMPETITION ENTRY ==="
  eid <- repeatUntil "Enter entry_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn eid
  case mrow of
    Nothing -> putStrLn "⚠️  No entry with such ID."
    Just row -> do
      putStrLn "About to delete:"
      printRow row
      putStrLn "Type YES to confirm deletion. Any other input = cancel."
      putStr "> "
      ok <- getLine
      if ok == "YES"
        then do
          eres <- try (R.deleteById conn eid) :: IO (Either SomeException Int64)
          case eres of
            Right n -> putStrLn $ "✅ Rows deleted: " ++ show n
            Left  e -> putStrLn $ "⛔ Delete failed: " ++ displayException e
        else putStrLn "Cancelled."

competitionEntriesScreen :: Connection -> IO ()
competitionEntriesScreen conn = loop
  where
    loop = do
      putStrLn ""
      putStrLn "=== Console CRUD for competition_entries ==="
      putStrLn "  1) Show all entries"
      putStrLn "  2) Add entry"
      putStrLn "  3) Update entry"
      putStrLn "  4) Delete entry"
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
