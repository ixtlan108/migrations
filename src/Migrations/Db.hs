module Migrations.Db where

import Control.Exception (bracket)
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query

main :: IO ()
main = do
  let settings =
        defaultConnectSettings
          { csHost = "localhost",
            csDatabase = "master",
            csAuthentication = SqlPassword "sa" "password"
          }
  bracket (connectWith settings) close $ \conn -> do
    [Only n] <- query_ conn "SELECT 2 + 2" :: IO [Only Int]
    print n
