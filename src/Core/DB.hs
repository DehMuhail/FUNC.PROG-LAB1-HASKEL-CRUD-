
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ImportQualifiedPost #-}

module Core.DB
  ( withConnected
  , printConnHints
  ) where

import Control.Exception (try, SomeException)
import Control.Concurrent (threadDelay)
import System.Process (readProcess)
import Database.MySQL.Simple

dbUser, dbPass, dbName :: String
dbUser = "appuser1"
dbPass = "pass"
dbName = "sports_faculty"
dbPort :: Int
dbPort = 3306

getWindowsHostFromResolv :: IO String
getWindowsHostFromResolv = do
  out <- readProcess "sh" ["-c", "awk '/nameserver/{print $2; exit}' /etc/resolv.conf"] ""
  pure (takeWhile (/= '\n') out)

mkConnectInfo :: String -> ConnectInfo
mkConnectInfo host = defaultConnectInfo
  { connectHost     = host
  , connectPort     = fromIntegral dbPort
  , connectUser     = dbUser
  , connectPassword = dbPass
  , connectDatabase = dbName
  }

withConnected :: (Connection -> IO a) -> IO a
withConnected action = go (1 :: Int) 
  where
    go n = do
      host <- getWindowsHostFromResolv
      putStrLn $ "ℹ️ Windows host detected: " ++ host ++ ", attempt #" ++ show n
      let ci = mkConnectInfo host
      eres <- try (connect ci) :: IO (Either SomeException Connection)
      case eres of
        Right c -> action c >>= \r -> close c >> pure r
        Left  e -> do
          putStrLn "❌ Connection failed."
          putStrLn $ "Reason: " <> show e
          printConnHints
          putStrLn "⏳ Retrying in 3 seconds…"
          threadDelay (3 * 1000 * 1000)
          go (n + 1)

printConnHints :: IO ()
printConnHints = do
  putStrLn "💡 Connection hints:"
  putStrLn "   1) Is MySQL listening on 0.0.0.0:3306 on Windows?"
  putStrLn "   2) Does Windows Firewall allow inbound TCP 3306?"
  putStrLn "   3) Does user 'appuser1' have host='%' (or WSL subnet) in MySQL?"
  putStrLn "   4) Check current Windows IP in /etc/resolv.conf (WSL)."
