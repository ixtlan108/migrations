module Migrations.DB.Postgres where

-- import qualified Data.Text as T
-- import qualified Hasql.Connection.Settings as Settings
-- import Hasql.Connection.Settings (Settings (..))

import qualified Hasql.Connection as Connection
import qualified Hasql.Connection.Settings as Settings
import Hasql.Decoders (Result, Row)
import qualified Hasql.Decoders as D
import qualified Hasql.Encoders as E
import Hasql.Session (Session)
import qualified Hasql.Session as Session
import Hasql.Statement (Statement)
import qualified Hasql.Statement as Stat
import Migrations.DB.Types (PgMig (..))
import qualified Pqi.Ffi as Ffi

--
-- import Hasql.Transaction qualified as Transaction
-- import Hasql.Transaction.Sessions qualified as TransactionSessions
-- import Pqi.Ffi qualified  -- from "pqi-ffi"

selectMigsSession :: Session [PgMig]
selectMigsSession = Session.statement () selectMigsStatement

selectMigsStatement :: Statement () [PgMig]
selectMigsStatement =
  Stat.preparable "select version,comment from art.migrations order by version" E.noParams migsDecoder

migsDecoder :: Result [PgMig]
migsDecoder = D.rowList migDecoder

migDecoder :: Row PgMig
migDecoder =
  PgMig
    <$> D.column (D.nonNullable D.int4)
    <*> D.column (D.nonNullable D.varchar)

-- <*> D.column (D.nonNullable D.text)

connectionSettings :: Settings.Settings
connectionSettings =
  mconcat
    [ Settings.hostAndPort "localhost" 5432,
      Settings.user "klaxton",
      Settings.password "ok",
      Settings.dbname "klaxton"
    ]

fetch :: IO [PgMig]
fetch = do
  Connection.acquire Ffi.adapter connectionSettings >>= \connectionResult ->
    case connectionResult of
      Left errMsg ->
        putStrLn "error"
          *> pure []
      Right connection -> do
        queryResult <- Connection.use connection selectMigsSession
        Connection.release connection
        case queryResult of
          Right result -> return result
          Left err -> error $ show err

-- import qualified Hasql.Connection as Connection
-- import qualified Hasql.Session as Session
-- import qualified Hasql.Statement as Statement
-- import qualified Hasql.Decoders as D
-- import qualified Hasql.Encoders as E
--
-- main :: IO ()
-- main = do
--   Right connection <- Connection.acquire Pqi.Ffi.adapter connectionSettings
--   result <- Connection.use connection mySession
--   print result
--   Connection.release connection
--
-- mySession :: Session [Int64]
-- mySession = Session.statement () myStatement
--
-- myStatement :: Statement () [Int64]
-- myStatement = Statement.Statement "SELECT 1" E.noParams (D.rowsVector (D.value D.int8)) True

-- Connection.acquire Pqi.Ffi.adapter connectionSettings

-------------------------------
-- fetchFromDB :: IO [Task]
-- fetchFromDB =
--   let
--     connectionSettings :: Hasql.Connection.Settings
--     connectionSettings =
--       Hasql.Connection.settings
--         "localhost"
--         (fromInteger 5432)
--         "Haskell-student"
--         "Why-are-you-putting-credentials-in-code?-You-absolute-potato!"
--         "todolists"
--   in do
--     connectionResult <- Hasql.Connection.acquire connectionSettings
--     case connectionResult of
--       Left (Just errMsg) -> error $ StrictUTF8.toString errMsg
--       Left Nothing -> error "Unspecified connection error"
--       Right connection -> do
--         queryResult <- Hasql.Session.run selectTasksSession connection
--         Hasql.Connection.release connection
--         case queryResult of
--           Right result -> return result
--           Left err -> error $ show err
--
--
-- >>> How do I use E.param to pass query parameters in hasql 2.x?
-- --
-- `E.param` lifts a single value encoder (wrapped in a nullability wrapper) to a `Params` encoder for one `$n` placeholder. You compose multiple params with `<>`:
--
-- ```haskell
-- -- Signature:
-- -- param :: NullableOrNot Value a -> Params a
-- -- nonNullable :: Value a -> NullableOrNot Value a
-- -- nullable    :: Value a -> NullableOrNot Value a
-- ```
--

-- ** Example with a tuple input:**

--
-- ```haskell
-- -- Statement that filters by version and optionally by comment
-- selectMig :: Statement (Int32, Maybe Text) [Mig]
-- selectMig =
--   Statement.preparable
--     "SELECT version, comment FROM todolist_ch5 WHERE version = $1 AND ($2::text IS NULL OR comment = $2)"
--     params
--     tasksDecoder
--   where
--     params :: E.Params (Int32, Maybe Text)
--     params =
--       (fst >$< E.param (E.nonNullable E.int4)) <>
--       (snd >$< E.param (E.nullable E.text))
-- ```
--

-- ** Key pieces:**

--

-- | Part | Role |
-- |------|------|
-- | `E.param` | Associates one value encoder with one `$n` placeholder |
-- | `E.nonNullable` / `E.nullable` | Declares whether the value can be SQL `NULL` |
-- | `>$<` (contramap) | Extracts the field from the input type (e.g. `fst`, `snd`, or a record accessor) |
-- | `<>` (monoid append) | Concatenates multiple params in positional order |
--
-- **With a record input:**
--
-- ```haskell
-- data Filter = Filter { fVersion :: Int32, fComment :: Maybe Text }
--
-- filterParams :: E.Params Filter
-- filterParams =
--   (fVersion >$< E.param (E.nonNullable E.int4)) <>
--   (fComment >$< E.param (E.nullable E.text))
-- ```
--
-- The order of `<>` must match the `$1, $2, ...` positions in your SQL. If you have many params, `Contravariant.Extras.contrazip2`/`contrazip3` can reduce boilerplate, and `mconcat [ ... ]` is equivalent to chaining `<>`.
