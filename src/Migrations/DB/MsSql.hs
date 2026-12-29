{-# LANGUAGE DeriveAnyClass #-}

module Migrations.DB.MsSql where

import Data.Text (Text)
import Database.MSSQLServer.Connection (Connection)
import qualified Database.MSSQLServer.Connection as C
import Database.MSSQLServer.Query (FromRow)
import qualified Database.MSSQLServer.Query as Q
import GHC.Generics (Generic)
import Migrations.Types (Database (..))
import qualified Migrations.Types as T
import System.Environment (lookupEnv)

user :: String
user = "Satosh"

data DbMig = DbMig
  { version :: Int,
    comment :: Text
  }
  deriving (Show, Generic, FromRow)

getPassword :: IO (Maybe String)
getPassword =
  lookupEnv "AZURE_DB_PWD"

getConn :: Database -> String -> IO Connection
getConn db pwd =
  let settings =
        C.defaultConnectSettings
          { C.csHost = "klaxton.database.windows.net",
            C.csPort = 1433,
            C.csDatabase = T.databaseName db,
            C.csAuthentication = C.SqlPassword user pwd
          }
   in C.connectWith settings

fetchMigrations :: Connection -> IO [DbMig]
fetchMigrations conn =
  Q.query_ conn "select version,comment from art.migrations order by version"
