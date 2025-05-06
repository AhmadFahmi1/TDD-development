{-# LANGUAGE OverloadedStrings #-}
module LogWriter (tap) where

import           Data.Time  (getCurrentTime)
import           System.IO  (appendFile)

logFile :: FilePath
logFile = "test-log.txt"

tap :: String -> IO ()
tap msg = do
  now <- getCurrentTime
  appendFile logFile ("\n===== " ++ show now ++ " =====\n")
  appendFile logFile msg
