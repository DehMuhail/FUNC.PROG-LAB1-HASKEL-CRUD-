{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ImportQualifiedPost #-}

module Main where

import GHC.IO.Encoding (setLocaleEncoding)
import System.IO (hSetBuffering, BufferMode(LineBuffering), stdin, stdout, hSetEncoding, utf8)

import Core.DB (withConnected, printConnHints)
import CLI.Menu (mainRouter)

main :: IO ()
main = do
  setLocaleEncoding utf8
  hSetEncoding stdin  utf8
  hSetEncoding stdout utf8
  hSetBuffering stdin  LineBuffering
  hSetBuffering stdout LineBuffering

  putStrLn "🚀 Console CRUD. Trying to connect to MariaDB/MySQL (Windows)…"
  withConnected $ \conn -> do
    putStrLn "✅ Connection established. Opening main menu."
    mainRouter conn
  putStrLn "ℹ️ Finished."
  printConnHints
