{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ImportQualifiedPost #-}

module Main where

import Control.Exception (try, SomeException)
import Database.MySQL.Simple
import System.Process (readProcess)
import Data.Maybe (fromMaybe)
import System.IO (hSetBuffering, BufferMode(LineBuffering), stdin, stdout, hSetEncoding, utf8)
import Text.Read (readMaybe)
import Data.Char (isAscii, isLetter, isSpace, toLower)
import GHC.IO.Encoding (setLocaleEncoding)

-- ===========================
--  NETWORK HELPER (WSL -> Win)
-- ===========================
getWindowsHostFromResolv :: IO String
getWindowsHostFromResolv = do
  out <- readProcess "sh" ["-c", "awk '/nameserver/{print $2; exit}' /etc/resolv.conf"] ""
  pure (takeWhile (/= '\n') out)


trim :: String -> String
trim = f . f where f = reverse . dropWhile isSpace

repeatUntil :: String -> (String -> Either String a) -> IO a
repeatUntil prompt validate = do
  putStrLn prompt
  putStr "> "
  line <- getLine
  case validate (trim line) of
    Right v -> pure v
    Left err -> do
      putStrLn $ "⛔ " ++ err
      repeatUntil prompt validate

readInt :: String -> Maybe Int
readInt = readMaybe

validateRole :: String -> Either String String
validateRole s0 =
  let s = map toLower (trim s0)
  in case s of
       "student" -> Right s
       "teacher" -> Right s
       _ -> Left "Allowed values are 'student' or 'teacher' (case insensitive). Example: student"


isLatinLetterOrSep :: Char -> Bool
isLatinLetterOrSep c =
  (isAscii c && isLetter c) || c == '-' || isSpace c

validateName :: String -> Either String String
validateName s
  | null s          = Left "Empty string is not allowed."
  | length s > 40   = Left "Too long (max 40 characters)."
  | all isLatinLetterOrSep s = Right s
  | otherwise       = Left "Only latin letters, space and dash are allowed. Examples: John, Mary-Jane, Van Damme"

printInputRules :: IO ()
printInputRules = do
  putStrLn "ℹ️  Input rules:"
  putStrLn "   • Role: only 'student' or 'teacher' (case insensitive)."
  putStrLn "   • First/Last name: latin letters, space, dash; length 1–40."
  putStrLn "   • Examples: Role = student, First name = John, Last name = Smith"
  putStrLn ""


type PersonRow = (Int, String, String, String)

fetchPersonById :: Connection -> Int -> IO (Maybe PersonRow)
fetchPersonById conn pid = do
  rows <- query conn
                "SELECT person_id, role, first_name, last_name FROM persons WHERE person_id = ?"
                (Only pid) :: IO [PersonRow]
  pure $ case rows of
    []    -> Nothing
    (x:_) -> Just x

printPersonRow :: PersonRow -> IO ()
printPersonRow (pid, r, f, l) =
  putStrLn $ show pid ++ " | " ++ r ++ " | " ++ f ++ " | " ++ l

printMenu :: IO ()
printMenu = do
  putStrLn ""
  putStrLn "=== Console CRUD for persons ==="
  putStrLn "Available actions:"
  putStrLn "  1) Show all persons"
  putStrLn "  2) Add person"
  putStrLn "  3) Update person (first_name, last_name)"
  putStrLn "  4) Delete person"
  putStrLn "  5) Help: input rules"
  putStrLn "  6) Exit"
  putStr   "Choose option (1-6): "

menuLoop :: Connection -> IO ()
menuLoop conn = do
  printMenu
  choice <- getLine
  case choice of
    "1" -> listPersons conn >> menuLoop conn
    "2" -> addPerson conn >> menuLoop conn
    "3" -> updatePerson conn >> menuLoop conn
    "4" -> deletePerson conn >> menuLoop conn
    "5" -> printInputRules >> menuLoop conn
    "6" -> putStrLn "Goodbye!"
    _   -> putStrLn "Unknown option. Enter 1-6." >> menuLoop conn


listPersons :: Connection -> IO ()
listPersons conn = do
  rows <- query_ conn
    "SELECT person_id, role, first_name, last_name FROM persons ORDER BY person_id"
    :: IO [PersonRow]
  putStrLn ""
  putStrLn "person_id | role     | first_name          | last_name"
  putStrLn "--------------------------------------------------------"
  if null rows
    then putStrLn "(empty)"
    else mapM_ printPersonRow rows

addPerson :: Connection -> IO ()
addPerson conn = do
  putStrLn ""
  putStrLn "=== ADD PERSON ==="
  printInputRules
  r <- repeatUntil "Enter role (student / teacher):" validateRole
  f <- repeatUntil "Enter first name (latin, 1–40):" validateName
  l <- repeatUntil "Enter last name (latin, 1–40):" validateName
  n <- execute conn
        "INSERT INTO persons (role, first_name, last_name) VALUES (?,?,?)"
        (r, f, l)
  putStrLn $ "✅ Rows added: " ++ show n

updatePerson :: Connection -> IO ()
updatePerson conn = do
  putStrLn ""
  putStrLn "=== UPDATE PERSON (first_name, last_name) ==="
  pid <- repeatUntil "Enter ID (integer):" $
           \s -> maybe (Left "ID must be an integer.") Right (readInt s)
  mrow <- fetchPersonById conn pid
  case mrow of
    Nothing -> putStrLn "⚠️  No record found with such ID."
    Just row@(_pid, _r, oldF, oldL) -> do
      putStrLn "Current record:"
      printPersonRow row
      putStrLn ""
      putStrLn "Enter NEW values for first and last name."
      printInputRules
      f <- repeatUntil ("New first name (was: " ++ oldF ++ "):") validateName
      l <- repeatUntil ("New last name  (was: " ++ oldL ++ "):") validateName
      n <- execute conn
             "UPDATE persons SET first_name = ?, last_name = ? WHERE person_id = ?"
             (f, l, pid)
      putStrLn $ "✅ Rows updated: " ++ show n

deletePerson :: Connection -> IO ()
deletePerson conn = do
  putStrLn ""
  putStrLn "=== DELETE PERSON ==="
  pid <- repeatUntil "Enter ID (integer) to delete:" $
           \s -> maybe (Left "ID must be an integer.") Right (readInt s)
  mrow <- fetchPersonById conn pid
  case mrow of
    Nothing -> putStrLn "⚠️  No record found with such ID."
    Just row -> do
      putStrLn "To delete:"
      printPersonRow row
      putStrLn "Type YES to confirm deletion. Any other input = cancel."
      putStr "> "
      ok <- getLine
      if trim ok == "YES"
        then do
          n <- execute conn "DELETE FROM persons WHERE person_id = ?" (Only pid)
          putStrLn $ "✅ Rows deleted: " ++ show n
        else putStrLn "Cancelled."

-- ===========================
--  main: encoding + connection
-- ===========================
main :: IO ()
main = do
  setLocaleEncoding utf8
  hSetEncoding stdin  utf8
  hSetEncoding stdout utf8
  hSetBuffering stdin  LineBuffering
  hSetBuffering stdout LineBuffering

  putStrLn "🚀 Trying to connect to MariaDB/MySQL (Windows)…"

  let hardcodedHost = Just "172.27.192.1"
  dynHost <- getWindowsHostFromResolv
  let chosenHost = fromMaybe dynHost hardcodedHost

  let ci = defaultConnectInfo
            { connectHost     = chosenHost
            , connectPort     = 3306
            , connectUser     = "appuser1"
            , connectPassword = "pass"
            , connectDatabase = "sports_faculty"
            }

  econn <- try (connect ci) :: IO (Either SomeException Connection)
  case econn of
    Left e -> do
      putStrLn "❌ Connection failed."
      putStrLn $ "Reason: " <> show e
    Right conn -> do
      putStrLn "✅ Connection successful! Opening CRUD menu…"
      menuLoop conn
      putStrLn "Closing connection."
      close conn
