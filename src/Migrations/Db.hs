module Migrations.Db where

import Control.Exception (bracket)
import qualified Database.MSSQLServer.Connection as C
import Database.MSSQLServer.Query (Only (..))
import qualified Database.MSSQLServer.Query as Q
import Migrations.Types (Database (..), databaseName)
import System.Environment (lookupEnv)

user :: String
user = "Satosh"

getPassword :: IO (Maybe String)
getPassword =
  lookupEnv "AZURE_DB_PWD"

azure :: Database -> IO ()
azure db =
  getPassword >>= \pwd ->
    case pwd of
      Nothing ->
        putStrLn "Environment variable AZURE_DB_PWD not set"
      Just pwd1 ->
        let settings =
              C.defaultConnectSettings
                { C.csHost = "klaxton.database.windows.net",
                  C.csPort = 1433,
                  C.csDatabase = databaseName db,
                  C.csAuthentication = C.SqlPassword user pwd1
                }
         in bracket (C.connectWith settings) C.close $ \conn -> do
              [Only n] <- Q.query_ conn "select top 1 comment from art.migrations order by version desc" :: IO [Only String]
              print n

postgres :: Database -> IO ()
postgres db =
  pure ()
