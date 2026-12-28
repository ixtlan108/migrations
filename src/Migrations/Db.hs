{-# LANGUAGE DeriveAnyClass #-}

module Migrations.Db where

-- import Control.Exception (bracket)
import Control.Exception (finally)
-- import Database.MSSQLServer.Query (Only (..))

-- import Data.Text.IO (hPutStrLn)

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask)
import qualified Data.ByteString.Lazy as BL
import Data.Char (ord)
import Data.Csv (FromRecord (parseRecord), HasHeader (..), (.!))
import qualified Data.Csv as Csv
import Data.Text (Text)
import Data.Vector (Vector)
import qualified Data.Vector as V
import Database.MSSQLServer.Connection (Connection)
import qualified Database.MSSQLServer.Connection as C
import Database.MSSQLServer.Query (FromRow)
import qualified Database.MSSQLServer.Query as Q
import GHC.Generics (Generic)
import Migrations.Types (Database (..), Env2 (..))
import qualified Migrations.Types as T
import System.Environment (lookupEnv)
import System.IO (Handle, IOMode (..), hPutStrLn, withFile)
import Text.Printf (printf)

data DbMig = DbMig
  { version :: Int,
    comment :: Text
  }
  deriving (Show, Generic, FromRow)

instance FromRecord DbMig where
  parseRecord v =
    DbMig <$> v .! 0 <*> v .! 1

someFunc :: IO (Either String (Vector DbMig))
someFunc = do
  let opts = Csv.defaultDecodeOptions {Csv.decDelimiter = fromIntegral (ord ';')}
  csvData <- BL.readFile "/Users/zeus/Projects/tmp/.ds_ax/etradejanitor2/haskell/migrations/photo_riga_2.csv"
  case Csv.decodeWith opts HasHeader csvData of
    Left err ->
      pure $ Left $ "Error decoding CSV: " ++ err
    Right records ->
      pure $ Right records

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
            C.csDatabase = T.databaseName db,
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

writeDbMigsToCsv :: ReaderT Env2 IO (Vector DbMig)
writeDbMigsToCsv =
  ask >>= \env ->
    let fp = T.home env.site <> T.csvName env.db
     in liftIO $
          getPassword >>= \pwd ->
            case pwd of
              Nothing ->
                putStrLn "Password not set"
                  *> pure V.empty
              Just pwd2 ->
                getConn MsSql pwd2 >>= \conn ->
                  finally
                    ( fetchMigrations conn >>= \result ->
                        writeDbMigsToCsv' fp result
                          *> putStrLn ("DbMigs written to CSV: " <> fp)
                          *> pure (V.fromList result)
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

----------------------------------------------------------
----------------------- HASQL ----------------------------
----------------------------------------------------------

-- Here's a practical example covering a basic query, pooling, and a transaction:
--
-- ```haskell
-- {-# LANGUAGE OverloadedStrings #-}
-- module Main where
--
-- import qualified Data.Text as T
-- import qualified Data.Vector as V
-- import qualified Hasql.Decoders as D
-- import qualified Hasql.Encoders as E
-- import qualified Hasql.Session as Session
-- import qualified Hasql.Statement as Statement
-- import qualified Hasql.Connection as Connection
-- import qualified Hasql.Connection.Setting as Settings
-- import qualified Hasql.Connection.Setting.Connection as ConnSettings
-- import qualified Hasql.Transaction as Transaction
-- import qualified Hasql.Transaction.Sessions as TransactionSessions
-- import qualified Pqi.Ffi
-- import qualified Hasql.Pool as Pool
--
-- -- ─── Types ───────────────────────────────────────────────────────────────────
--
-- data User = User
--   { userId  :: Int64
--   , userName :: T.Text
--   }
--   deriving (Show, Eq)
--
-- -- ─── Statements ──────────────────────────────────────────────────────────────
--
-- insertUser :: Statement T.Text Int64
-- insertUser = Statement sql encoder decoder True
--   where
--     sql = "INSERT INTO users (name) VALUES ($1) RETURNING id"
--     encoder = E.value E.text
--     decoder = D.singleRow (D.value D.int8)
--
-- selectUser :: Statement Int64 (Maybe User)
-- selectUser = Statement sql encoder decoder True
--   where
--     sql = "SELECT id, name FROM users WHERE id = $1"
--     encoder = E.value E.int8
--     decoder = D.maybeRow (D.value D.int8 <> D.value D.text)
--     -- Note: decode into a tuple, then construct User in the session
--
-- selectUsersByName :: Statement T.Text [User]
-- selectUsersByName = Statement sql encoder decoder True
--   where
--     sql = "SELECT id, name FROM users WHERE name = $1"
--     encoder = E.value E.text
--     decoder = D.row (D.value D.int8 <> D.value D.text)
--
-- -- ─── Sessions ────────────────────────────────────────────────────────────────
--
-- createUser :: T.Text -> Session Int64
-- createUser name = Session.statement name insertUser
--
-- getUser :: Int64 -> Session User
-- getUser id = do
--   (uid, name) <- Session.statement id (selectUser' :: Statement Int64 (Int64, T.Text))
--   pure $ User uid name
--   where
--     selectUser' = Statement sql encoder decoder True
--       where
--         sql = "SELECT id, name FROM users WHERE id = $1"
--         encoder = E.value E.int8
--         decoder = D.singleRow (D.value D.int8 <> D.value D.text)
--
-- -- ─── Transaction ─────────────────────────────────────────────────────────────
--
-- transferFunds :: Int64 -> Int64 -> Int -> Transaction ()
-- transferFunds fromId toId amount = do
--   Transaction.statement (fromId, amount) debit
--   Transaction.statement (toId, amount) credit
--   where
--     debit = Statement "UPDATE accounts SET balance = balance - $2 WHERE id = $1"
--                  (E.value E.int8 <> E.value E.int8)
--                  (D.noResult)
--                  True
--     credit = Statement "UPDATE accounts SET balance = balance + $2 WHERE id = $1"
--                   (E.value E.int8 <> E.value E.int8)
--                   (D.noResult)
--                   True
--
-- -- ─── Main ────────────────────────────────────────────────────────────────────
--
-- main :: IO ()
-- main = do
--   -- 1. Single connection (for simple use)
--   Right conn <- Connection.acquire Pqi.Ffi.adapter connSettings
--   result <- Connection.use conn (createUser "Alice")
--   print result  -- Right 1
--   Connection.close conn
--
--   -- 2. Connection pool (for concurrent work)
--   pool <- Pool.acquire PoolConfig
--   result2 <- Pool.use pool (getUser 1)
--   print result2  -- Right (User {userId = 1, userName = "Alice"})
--   Pool.release pool
--
--   -- 3. Transaction (auto-retries on conflict)
--   Right conn2 <- Connection.acquire Pqi.Ffi.adapter connSettings
--   result3 <- Connection.use conn2
--     (TransactionSessions.transaction Transaction.Serializable Transaction.Write
--        (transferFunds 1 2 50))
--   print result3
--   Connection.close conn2
--
--   where
--     connSettings =
--       mconcat
--         [ Settings.hostAndPort "localhost" 5432
--         , Settings.user "postgres"
--         , Settings.password "postgres"
--         , Settings.dbname "mydb"
--         ]
--     PoolConfig = Pool.Config
--       { Pool.poolSize = 10
--       , Pool.poolTimeout = 30
--       , Pool.poolSettings = connSettings
--       }
-- ```
--

-- ** Key concepts at a glance:**

--

-- | Concept | Type | Role |
-- |---|---|---|
-- | `Statement a b` | one prepared query | SQL + encoder `a` + decoder `b` + prepare flag |
-- | `Session a` | monadic batch of statements | composes multiple statements on one connection |
-- | `Transaction a` | retriable transaction | like STM — auto-retries on conflict |
-- | `Pool` | connection pool | `use` borrows a connection, runs a session, returns it |
--
-- **Encoder/decoder combinators** (the most-used ones):
--
-- ```haskell
-- -- Encoding parameters:
-- E.value E.int8            -- single Int64
-- E.value E.text            -- single Text
-- E.value E.int8 <> E.value E.text  -- two params, concatenated
--
-- -- Decoding results:
-- D.singleRow (D.value D.int8 <> D.value D.text)  -- exactly one row → (Int64, Text)
-- D.maybeRow (D.value D.int8 <> D.value D.text)   -- zero or one row
-- D.row (D.value D.int8 <> D.value D.text)        -- many rows → [(Int64, Text)]
-- D.noResult                                    -- no result (INSERT/UPDATE/DELETE)
-- ```
--
-- **Note on v2.0**: the latest `hasql` (2.x) requires passing a transport adapter explicitly — `Pqi.Ffi.adapter` (libpq-backed, stable) or `Pqi.Native.adapter` (pure Haskell, alpha). If you're on 1.x, the old `Connection.acquire settings` / `Session.run session conn` API still works.

----------------------------------------------------------
--------------------- HASQL 2.2.x ------------------------
----------------------------------------------------------
-- Here's a clean, corrected example for **hasql 2.x** with the `pqi-ffi` (libpq-backed) adapter:

-- ```haskell
-- {-# LANGUAGE OverloadedStrings #-}
-- module Main where
--
-- import qualified Data.Text as T
-- import Hasql.Connection qualified as Connection
-- import Hasql.Connection.Settings qualified as Settings
-- import Hasql.Decoders qualified as D
-- import Hasql.Encoders qualified as E
-- import Hasql.Session qualified as Session
-- import Hasql.Statement qualified as Statement
-- import Hasql.Transaction qualified as Transaction
-- import Hasql.Transaction.Sessions qualified as TransactionSessions
-- import Pqi.Ffi qualified  -- from "pqi-ffi"
--
-- -- ─── Statements ──────────────────────────────────────────────────────────────
--
-- insertUser :: Statement T.Text Int64
-- insertUser = Statement sql encoder decoder True
--   where
--     sql     = "INSERT INTO users (name) VALUES ($1) RETURNING id"
--     encoder = E.value E.text
--     decoder = D.singleRow (D.value D.int8)
--
-- selectUser :: Statement Int64 (Maybe (Int64, T.Text))
-- selectUser = Statement sql encoder decoder True
--   where
--     sql     = "SELECT id, name FROM users WHERE id = $1"
--     encoder = E.value E.int8
--     decoder = D.maybeRow (D.value D.int8 <> D.value D.text)
--
-- -- ─── Sessions ────────────────────────────────────────────────────────────────
--
-- createUser :: T.Text -> Session Int64
-- createUser name = Session.statement name insertUser
--
-- -- Note: Session.sql became Session.script in 2.x
-- runScript :: Session ()
-- runScript = Session.script "SET search_path TO public"
--
-- -- ─── Transaction ─────────────────────────────────────────────────────────────
--
-- transferFunds :: Int64 -> Int64 -> Int64 -> Transaction ()
-- transferFunds fromId toId amount = do
--   Transaction.statement (fromId, amount) debit
--   Transaction.statement (toId, amount) credit
--   where
--     debit = Statement
--       "UPDATE accounts SET balance = balance - $2 WHERE id = $1"
--       (E.value E.int8 <> E.value E.int8)
--       D.noResult
--       True
--     credit = Statement
--       "UPDATE accounts SET balance = balance + $2 WHERE id = $1"
--       (E.value E.int8 <> E.value E.int8)
--       D.noResult
--       True
--
-- -- ─── Main ────────────────────────────────────────────────────────────────────
--
-- main :: IO ()
-- main = do
--   Right connection <- Connection.acquire Pqi.Ffi.adapter settings
--
--   -- Run a session (Connection.run → Connection.use in 2.x)
--   result <- Connection.use connection (createUser "Alice")
--   print result  -- Right 1
--
--   -- Transaction (auto-retries on Serializable conflict)
--   txResult <- Connection.use connection
--     (TransactionSessions.transaction Transaction.Serializable Transaction.Write
--        (transferFunds 1 2 50))
--   print txResult
--
--   Connection.close connection
--
--   where
--     settings =
--       mconcat
--         [ Settings.hostAndPort "localhost" 5432
--         , Settings.user "postgres"
--         , Settings.password "postgres"
--         , Settings.dbname "mydb"
--         -- Prepared statements enabled by default.
--         -- For pgbouncer: Settings.noPreparedStatements True
--         ]
-- ```
--

-- ** `cabal.project` / package deps:**

--
-- ```yaml
-- dependencies:
--   - hasql
--   - pqi-ffi       # the libpq-backed adapter
--   - text
-- ```
--

-- ** What changed from 1.x → 2.x (the only breaking API diffs):**

--

-- | 1.x | 2.x |
-- |---|---|
-- | `Connection.acquire settings` | `Connection.acquire Pqi.Ffi.adapter settings` |
-- | `Connection.run conn session` | `Connection.use conn session` |
-- | `Session.sql "..."` | `Session.script "..."` |
-- | `Pool.acquire config` | `Pool.acquire Pqi.Ffi.adapter config` |
--
-- Everything else — `Statement`, encoders, decoders, `Transaction`, `hasql-pool` config fields — is unchanged. The adapter is just a record of IO closures that hasql calls to talk to the wire, so swapping `Pqi.Ffi.adapter` → `Pqi.Native.adapter` is a one-line change if you ever want to drop the C dependency.
