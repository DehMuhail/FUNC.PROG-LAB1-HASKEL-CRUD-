{-# LANGUAGE OverloadedStrings #-}
module Core.Validation
  ( trim
  , repeatUntil
  , readInt
  , validateRole
  , validateName
  , printInputRules
  , hr
  ) where

import Text.Read (readMaybe)
import Data.Char (isAscii, isLetter, isSpace, toLower)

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
  putStrLn "ℹ️ Input rules:"
  putStrLn "   • Role: only 'student' or 'teacher' (case insensitive)."
  putStrLn "   • First/Last name: latin letters, space, dash; length 1–40."
  putStrLn "   • Examples: Role=student, First name=John, Last name=Smith"
  putStrLn ""

hr :: IO ()
hr = putStrLn "--------------------------------------------------------"
