{-# LANGUAGE DeriveAnyClass #-}

module Migrations.Db where

-- import Control.Exception (bracket)
import Control.Exception (finally)
-- import Database.MSSQLServer.Query (Only (..))

-- import Data.Text.IO (hPutStrLn)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask)
import Data.Text (Text)
import Database.MSSQLServer.Connection (Connection)
import qualified Database.MSSQLServer.Connection as C
import Database.MSSQLServer.Query (FromRow)
import qualified Database.MSSQLServer.Query as Q
import GHC.Generics (Generic)
import Migrations.Types (Database (..), Env2, databaseName)
import System.Environment (lookupEnv)
import System.IO (Handle, IOMode (..), hPutStrLn, withFile)
import Text.Printf (printf)

data DbMig = DbMig
  { version :: Int,
    comment :: Text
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
  Q.query_ conn "select version,comment from art.migrations order by version"

writeMig :: Handle -> DbMig -> IO ()
writeMig h mig =
  hPutStrLn h $ printf ("%d;%s" :: String) mig.version mig.comment

writeDbMigsToCsv' :: FilePath -> [DbMig] -> IO ()
writeDbMigsToCsv' fn migs =
  withFile fn WriteMode $ \h ->
    hPutStrLn h "version;comment"
      *> mapM_ (writeMig h) migs

writeDbMigsToCsv :: FilePath -> ReaderT Env2 IO ()
writeDbMigsToCsv fp =
  liftIO $
    getPassword >>= \pwd ->
      case pwd of
        Nothing ->
          putStrLn "Password not set"
        Just pwd2 ->
          getConn MsSql pwd2 >>= \conn ->
            finally
              ( fetchMigrations conn >>= \result ->
                  writeDbMigsToCsv' fp result
                    *> putStrLn "DbMigs written to CSV"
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
--

-- The `:: String` annotation on `"%d;%s"` only pins the **format template** to `String` (which is what `printf` requires for its first argument). It says nothing about the *argument* types.
--
-- The argument types are determined by the format specifier constraints. In the `printf` package, `%s` has type `Show a => a` — it just calls `show` on whatever you pass. Since `Text` has a `Show` instance, `mig.comment :: Text` satisfies that constraint just fine.
--
-- In other words:
--

-- | Part | Type | Constrained by |
-- |------|------|---------------|
-- | `"%d;%s" :: String` | `String` (the template) | `printf`'s first argument |
-- | `mig.version` | `Int` (or whatever) | `%d` → `Integral a => a` |
-- | `mig.comment` | `Text` | `%s` → `Show a => a` |
--
-- The format string's type and the argument types are completely independent.
