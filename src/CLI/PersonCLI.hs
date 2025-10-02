{-# LANGUAGE OverloadedStrings #-}
module CLI.PersonCLI
  ( personsScreen
  ) where

import Database.MySQL.Simple (Connection)
import Core.Validation
  ( repeatUntil, readInt, validateRole, validateName, printInputRules, hr )
import Domain.Person (PersonRow)
import qualified Repo.PersonRepo as R

printRow :: PersonRow -> IO ()
printRow (pid, r, f, l) =
  putStrLn $ show pid ++ " | " ++ r ++ " | " ++ f ++ " | " ++ l

list :: Connection -> IO ()
list conn = do
  rows <- R.fetchAll conn
  putStrLn ""
  putStrLn "person_id | role     | first_name          | last_name"
  hr
  if null rows then putStrLn "(empty)" else mapM_ printRow rows

add :: Connection -> IO ()
add conn = do
  putStrLn ""
  putStrLn "=== ADD PERSON ==="
  printInputRules
  r <- repeatUntil "Enter role (student / teacher):" validateRole
  f <- repeatUntil "Enter first name (latin, 1–40):" validateName
  l <- repeatUntil "Enter last name  (latin, 1–40):" validateName
  n <- R.insertOne conn r f l
  putStrLn $ "✅ Rows added: " ++ show n

upd :: Connection -> IO ()
upd conn = do
  putStrLn ""
  putStrLn "=== UPDATE PERSON (first_name, last_name) ==="
  pid <- repeatUntil "Enter ID (integer):" $
           \s -> maybe (Left "ID must be an integer.") Right (readInt s)
  mrow <- R.fetchById conn pid
  case mrow of
    Nothing -> putStrLn "⚠️  No record found with such ID."
    Just row@(_pid, _r, oldF, oldL) -> do
      putStrLn "Current record:"
      printRow row
      putStrLn ""
      putStrLn "Enter NEW values for first and last name."
      printInputRules
      f <- repeatUntil ("New first name (was: " ++ oldF ++ "):") validateName
      l <- repeatUntil ("New last name  (was: " ++ oldL ++ "):") validateName
      n <- R.updateNames conn pid f l
      putStrLn $ "✅ Rows updated: " ++ show n

del :: Connection -> IO ()
del conn = do
  putStrLn ""
  putStrLn "=== DELETE PERSON ==="
  pid <- repeatUntil "Enter ID (integer) to delete:" $
           \s -> maybe (Left "ID must be an integer.") Right (readInt s)
  mrow <- R.fetchById conn pid
  case mrow of
    Nothing -> putStrLn "⚠️  No record found with such ID."
    Just row -> do
      putStrLn "To delete:"
      printRow row
      putStrLn "Type YES to confirm deletion. Any other input = cancel."
      putStr "> "
      ok <- getLine
      if ok == "YES"
        then do
          n <- R.deleteById conn pid
          putStrLn $ "✅ Rows deleted: " ++ show n
        else putStrLn "Cancelled."

personsScreen :: Connection -> IO ()
personsScreen conn = loop
  where
    loop = do
      putStrLn ""
      putStrLn "=== Console CRUD for persons ==="
      putStrLn "  1) Show all persons"
      putStrLn "  2) Add person"
      putStrLn "  3) Update person (first_name, last_name)"
      putStrLn "  4) Delete person"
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
