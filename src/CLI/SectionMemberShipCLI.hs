{-# LANGUAGE OverloadedStrings #-}
module CLI.SectionMemberShipCLI
  ( sectionMemberShipScreen
  ) where

import Database.MySQL.Simple (Connection)
import qualified Repo.SectionMemberShipRepo as R
import qualified Repo.PersonRepo as RP
import qualified Repo.SectionRepo as RS
import Domain.SectionMemberShip (SectionMemberShipRow)
import Core.Validation
  ( hr
  , repeatUntil
  , readIntPositive
  , validateStatusActiveInactive
  )

import Control.Exception (try, SomeException, displayException)
import Data.Int (Int64)

printRow :: SectionMemberShipRow -> IO ()
printRow (mid, pid, sid, st) =
  putStrLn $ show mid ++ " | person_id=" ++ show pid
         ++ " | section_id=" ++ show sid ++ " | status=" ++ st

list :: Connection -> IO ()
list conn = do
  rows <- R.fetchAll conn
  putStrLn ""
  putStrLn "membership_id | person_id | section_id | status"
  hr
  if null rows then putStrLn "(empty)" else mapM_ printRow rows

listPersonsHint :: Connection -> IO ()
listPersonsHint conn = do
  ps <- RP.fetchAll conn
  putStrLn "Available persons (id | role | first last):"
  hr
  mapM_ (\(i, role, f, l) -> putStrLn (show i ++ " | " ++ role ++ " | " ++ f ++ " " ++ l)) ps
  hr

listSectionsHint :: Connection -> IO ()
listSectionsHint conn = do
  ss <- RS.fetchAll conn
  putStrLn "Available sections (id | name):"
  hr
  mapM_ (\(i,n,_) -> putStrLn (show i ++ " | " ++ n)) ss
  hr

add :: Connection -> IO ()
add conn = do
  putStrLn ""
  putStrLn "=== ADD SECTION MEMBERSHIP ==="
  listPersonsHint conn
  pid <- repeatUntil "Enter person_id (positive integer):" readIntPositive
  listSectionsHint conn
  sid <- repeatUntil "Enter section_id (positive integer):" readIntPositive
  st  <- repeatUntil "Enter status (active/inactive):" validateStatusActiveInactive
  eres <- try (R.insertOne conn pid sid st) :: IO (Either SomeException Int64)
  case eres of
    Right n -> putStrLn $ "✅ Rows added: " ++ show n
    Left  e -> putStrLn $ "⛔ Insert failed: " ++ displayException e

upd :: Connection -> IO ()
upd conn = do
  putStrLn ""
  putStrLn "=== UPDATE SECTION MEMBERSHIP ==="
  mid <- repeatUntil "Enter membership_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn mid
  case mrow of
    Nothing -> putStrLn "⚠️  No membership with such ID."
    Just (_mid, oldPid, oldSid, oldSt) -> do
      putStrLn $ "Current: person_id=" ++ show oldPid
      putStrLn $ "         section_id=" ++ show oldSid
      putStrLn $ "         status=" ++ oldSt
      listPersonsHint conn
      pid <- repeatUntil ("New person_id (was " ++ show oldPid ++ "):") readIntPositive
      listSectionsHint conn
      sid <- repeatUntil ("New section_id (was " ++ show oldSid ++ "):") readIntPositive
      st  <- repeatUntil ("New status (was " ++ oldSt ++ "):") validateStatusActiveInactive
      eres <- try (R.updateOne conn mid pid sid st) :: IO (Either SomeException Int64)
      case eres of
        Right n -> putStrLn $ "✅ Rows updated: " ++ show n
        Left  e -> putStrLn $ "⛔ Update failed: " ++ displayException e

del :: Connection -> IO ()
del conn = do
  putStrLn ""
  putStrLn "=== DELETE SECTION MEMBERSHIP ==="
  mid <- repeatUntil "Enter membership_id (positive integer):" readIntPositive
  mrow <- R.fetchById conn mid
  case mrow of
    Nothing -> putStrLn "⚠️  No membership with such ID."
    Just row -> do
      putStrLn "About to delete:"
      printRow row
      putStrLn "Type YES to confirm deletion. Any other input = cancel."
      putStr "> "
      ok <- getLine
      if ok == "YES"
        then do
          eres <- try (R.deleteById conn mid) :: IO (Either SomeException Int64)
          case eres of
            Right n -> putStrLn $ "✅ Rows deleted: " ++ show n
            Left  e -> putStrLn $ "⛔ Delete failed: " ++ displayException e
        else putStrLn "Cancelled."

sectionMemberShipScreen :: Connection -> IO ()
sectionMemberShipScreen conn = loop
  where
    loop = do
      putStrLn ""
      putStrLn "=== Console CRUD for section_membership ==="
      putStrLn "  1) Show all memberships"
      putStrLn "  2) Add membership"
      putStrLn "  3) Update membership"
      putStrLn "  4) Delete membership"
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
