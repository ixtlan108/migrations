{-# LANGUAGE DeriveAnyClass #-}

module Migrations.Db where

-- import Control.Exception (bracket)
import Control.Exception (finally)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import Database.MSSQLServer.Connection (Connection)
import qualified Database.MSSQLServer.Connection as C
-- import Database.MSSQLServer.Query (Only (..))
import Database.MSSQLServer.Query (FromRow)
import qualified Database.MSSQLServer.Query as Q
import GHC.Generics (Generic)
import Migrations.Types (Database (..), databaseName)
import System.Environment (lookupEnv)

data DbMig = DbMig
  { version :: Int,
    comment :: T.Text
  }
  deriving (Show, Generic, FromRow)

user :: String
user = "Satosh"

getPassword :: IO (Maybe String)
getPassword =
  lookupEnv "AZURE_DB_PWD"

getConn :: Database -> String -> IO Connection
getConn db pwd =
  let settings =
        C.defaultConnectSettings
          { C.csHost = "klaxton.database.windows.net",
            C.csPort = 1433,
            C.csDatabase = databaseName db,
            C.csAuthentication = C.SqlPassword user pwd
          }
   in C.connectWith settings

fetchMigrations :: Connection -> IO [DbMig]
fetchMigrations conn =
  Q.query_ conn "select version,comment from art.migrations order by version desc"

demo :: IO ()
demo = do
  pwd <- getPassword
  let pwd2 = fromMaybe "-" pwd
  conn <- getConn MsSql pwd2
  finally
    ( do
        result1 <- fetchMigrations conn
        putStrLn $ show result1
    )
    (C.close conn)

-- azure :: Database -> IO ()
-- azure db =
--   getPassword >>= \pwd ->
--     case pwd of
--       Nothing ->
--         putStrLn "Environment variable AZURE_DB_PWD not set"
--       Just pwd1 ->
--         let settings =
--               C.defaultConnectSettings
--                 { C.csHost = "klaxton.database.windows.net",
--                   C.csPort = 1433,
--                   C.csDatabase = databaseName db,
--                   C.csAuthentication = C.SqlPassword user pwd1
--                 }
--          in bracket (C.connectWith settings) C.close $ \conn -> do
--               [Only n] <- Q.query_ conn "select top 1 comment from art.migrations order by version desc" :: IO [Only String]
--               print n
