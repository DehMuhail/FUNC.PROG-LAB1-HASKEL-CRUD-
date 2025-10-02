{-# LANGUAGE OverloadedStrings #-}
module CLI.Menu
  ( mainRouter
  ) where

import Database.MySQL.Simple (Connection)
import Core.Validation (hr)
import CLI.PersonCLI (personsScreen)
import CLI.SectionCLI (sectionsScreen)

mainRouter :: Connection -> IO ()
mainRouter conn = loop
  where
    loop = do
      putStrLn ""
      putStrLn "=== Main menu ==="
      putStrLn "  1) persons"
      putStrLn "  2) sections"
      putStrLn "  3) Exit"
      putStr   "Choose (1-3): "
      ch <- getLine
      hr
      case ch of
        "1" -> personsScreen  conn >> loop
        "2" -> sectionsScreen conn >> loop
        "3" -> putStrLn "Goodbye!"
        _   -> putStrLn "Unknown option. Please enter 1-3." >> loop
