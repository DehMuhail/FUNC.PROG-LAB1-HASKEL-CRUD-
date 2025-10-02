{-# LANGUAGE OverloadedStrings #-}
module CLI.Menu
  ( mainRouter
  ) where

import Database.MySQL.Simple (Connection)
import Core.Validation (hr)

-- Screens
import CLI.PersonCLI            (personsScreen)
import CLI.SectionCLI           (sectionsScreen)
import CLI.VenueCLI             (venuesScreen)
import CLI.CompetitionCLI       (competitionsScreen)
import CLI.SectionScheduleCLI   (sectionScheduleScreen)

-- ВАЖНО: ты переименовал Membership → MemberShip, а entries — отдельный экран
import CLI.SectionMemberShipCLI (sectionMemberShipScreen)
import CLI.CompetitionEntryCLI  (competitionEntriesScreen)

mainRouter :: Connection -> IO ()
mainRouter conn = loop
  where
    loop = do
      putStrLn ""
      putStrLn "=== Main menu ==="
      putStrLn "  1) persons"
      putStrLn "  2) sections"
      putStrLn "  3) venues"
      putStrLn "  4) competitions"
      putStrLn "  5) section_schedule"
      putStrLn "  6) section_membership"
      putStrLn "  7) competition_entries"
      putStrLn "  8) Exit"
      putStr   "Choose (1-8): "
      ch <- getLine
      hr
      case ch of
        "1" -> personsScreen            conn >> loop
        "2" -> sectionsScreen           conn >> loop
        "3" -> venuesScreen             conn >> loop
        "4" -> competitionsScreen       conn >> loop
        "5" -> sectionScheduleScreen    conn >> loop
        "6" -> sectionMemberShipScreen  conn >> loop
        "7" -> competitionEntriesScreen conn >> loop
        "8" -> putStrLn "Goodbye!"
        _   -> putStrLn "Unknown option. Please enter 1-8." >> loop
