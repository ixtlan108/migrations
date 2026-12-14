module Migrations.Db where

import Control.Exception (bracket)
import qualified Database.MSSQLServer.Connection as C
import Database.MSSQLServer.Query (Only (..))
import qualified Database.MSSQLServer.Query as Q
import System.Environment (lookupEnv)

user :: String
user = "Satosh"

getPassword :: IO (Maybe String)
getPassword =
  lookupEnv "AZURE_DB_PWD"

azure :: IO ()
azure =
  getPassword >>= \pwd ->
    case pwd of
      Nothing ->
        putStrLn "Environment variable AZURE_DB_PWD not set"
      Just pwd1 ->
        let settings =
              C.defaultConnectSettings
                { C.csHost = "localhost",
                  C.csDatabase = "master",
                  C.csAuthentication = C.SqlPassword user pwd1
                }
         in bracket (C.connectWith settings) C.close $ \conn -> do
              [Only n] <- Q.query_ conn "SELECT 2 + 2" :: IO [Only Int]
              print n
