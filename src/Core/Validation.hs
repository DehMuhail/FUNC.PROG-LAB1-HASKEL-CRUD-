{-# LANGUAGE OverloadedStrings #-}
module Core.Validation
  ( trim
  , repeatUntil
  , readInt
  , readIntPositive
  , validateRole
  , validateName
  , validateTextLen
  , validateOptionalTextLen
  , validateDateYYYYMMDD
  , validateDow
  , validateStatusActiveInactive
  , validateRoleIn
  , validateTimeHHMMSS
  , printInputRules
  , hr
  ) where

import Text.Read (readMaybe)
import Data.Char (isAscii, isLetter, isSpace, toLower)
import Data.Time (Day, defaultTimeLocale)
import Data.Time.Format (parseTimeM)
import Data.Time.LocalTime (TimeOfDay)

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

readIntPositive :: String -> Either String Int
readIntPositive s =
  case readMaybe s :: Maybe Int of
    Nothing  -> Left "Integer is required."
    Just v   -> if v > 0 then Right v else Left "Must be a positive integer."

-- ------- persons-specific (kept) -------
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

-- ------- generic text/date/time/enums -------
validateTextLen :: Int -> String -> Either String String
validateTextLen maxLen s
  | null s             = Left "Value must not be empty."
  | length s > maxLen  = Left $ "Too long (max " ++ show maxLen ++ " characters)."
  | otherwise          = Right s

validateOptionalTextLen :: Int -> String -> Either String (Maybe String)
validateOptionalTextLen maxLen s
  | null s             = Right Nothing
  | length s > maxLen  = Left $ "Too long (max " ++ show maxLen ++ " characters)."
  | otherwise          = Right (Just s)

-- Date YYYY-MM-DD
validateDateYYYYMMDD :: String -> Either String Day
validateDateYYYYMMDD s =
  case parseTimeM True defaultTimeLocale "%F" s of
    Just d  -> Right d
    Nothing -> Left "Invalid date, expected format YYYY-MM-DD."

-- Time HH:MM:SS
validateTimeHHMMSS :: String -> Either String TimeOfDay
validateTimeHHMMSS s =
  case parseTimeM True defaultTimeLocale "%T" s of
    Just t  -> Right t
    Nothing -> Left "Invalid time, expected HH:MM:SS."

-- DOW enum: MO TU WE TH FR SA SU
validateDow :: String -> Either String String
validateDow s0 =
  let s = map toUpperAscii (trim s0)
      ok = s `elem` ["MO","TU","WE","TH","FR","SA","SU"]
  in if ok then Right s else Left "Allowed DOW: MO, TU, WE, TH, FR, SA, SU."
  where
    toUpperAscii c = if 'a' <= c && c <= 'z' then toEnum (fromEnum c - 32) else c

-- status enum: active | inactive
validateStatusActiveInactive :: String -> Either String String
validateStatusActiveInactive s0 =
  let s = map toLower (trim s0)
  in if s `elem` ["active","inactive"]
       then Right s
       else Left "Allowed status: active, inactive."

-- role_in enum: athlete | coach | judge
validateRoleIn :: String -> Either String String
validateRoleIn s0 =
  let s = map toLower (trim s0)
  in if s `elem` ["athlete","coach","judge"]
       then Right s
       else Left "Allowed role: athlete, coach, judge."

hr :: IO ()
hr = putStrLn "--------------------------------------------------------"
