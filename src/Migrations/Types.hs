{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Migrations.Types where

-- import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
-- import Data.Time.LocalTime (utcToLocalTime, getCurrentTimeZone)

data Migration
  = Migration
  { unix :: Int, -- UTCTime,
    comment :: String,
    tm :: String,
    loc :: Location
  }
  deriving (Show)

data Env = Env
  { site :: Site
  }
  deriving (Show)

data Env2 = Env2
  { site :: Site,
    db :: Database,
    fetchLatestMigs :: Bool
  }
  deriving (Show)

-- newtype REIO a = REIO
--   { runApp :: ReaderT Env IO a
--   }
--   deriving
--     ( Functor,
--       Applicative,
--       Monad,
--       MonadIO,
--       MonadReader Env
--     )

harborview :: FilePath
harborview = "/home/rcs/opt/etradejanitor2/database/migrations/"

ekebergvn :: FilePath
ekebergvn = "/home/rcs/opt/klaxton/PWSQLDB/database/migrations/"

montebello :: FilePath
montebello = "/Users/zeus/Projects/PWSQLDB/database/migrations/"

home :: Site -> FilePath
home HarborView = harborview
home Ekebergvn = ekebergvn
home Montebello = montebello

data Site = HarborView | Ekebergvn | Montebello
  deriving (Show, Eq)

data Location = LoPg | LoMs | LoShared | TcPg | TcMs | TcShared | InsPg | InsMs | InsShared
  deriving (Show)

data Database = Postgres | MsSql | PgTest | MsTest | Trader
  deriving (Show)

-- data Migration = Migration
--   { unix :: Int, -- UTCTime,
--     comment :: String,
--     tm :: String,
--     loc :: Location
--   }
--   deriving (Show)

locationPath :: Location -> FilePath
locationPath LoPg = "postgres"
locationPath LoMs = "mssql"
locationPath LoShared = "shared"
locationPath TcPg = "testcontainer/postgres"
locationPath TcMs = "testcontainer/mssql"
locationPath TcShared = "testcontainer/shared"
locationPath InsPg = "inserts/postgres"
locationPath InsMs = "inserts/mssql"
locationPath InsShared = "inserts/shared"

locationsFor :: Database -> [Location]
locationsFor Postgres =
  [LoShared, LoPg, InsShared, InsPg]
locationsFor MsSql =
  [LoShared, LoMs, InsShared, InsMs]
locationsFor PgTest =
  [LoShared, LoPg, TcShared, TcPg]
locationsFor MsTest =
  [LoShared, LoMs, TcShared, TcMs]
locationsFor Trader =
  [LoPg, InsPg]

databaseName :: Database -> String
databaseName Postgres = "klaxton"
databaseName PgTest = "klaxton_itest"
databaseName MsSql = "PWSQLDB"
databaseName MsTest = "PWSQLDB_ATEST"
databaseName Trader = "trader"

csvName :: Database -> String
csvName Postgres = "csv/postgres.csv"
csvName PgTest = "csv/tcp.csv"
csvName MsSql = "csv/mssql.csv"
csvName MsTest = "csv/tcm.csv"
csvName Trader = "csv/trader.csv"

-- formatTime defaultTimeLocale "%a %b %e %H:%M:%S %Y"
-- formatTime defaultTimeLocale "%a %b %e %H:%M %Y"

-- let tm = posixSecondsToUTCTime (fromIntegral (read unixtime :: Integer))
--  in Just $ Migration tm comment

-- Down is faster — it's a newtype, so GHC erases the constructor entirely at compile time.
-- The comparison is just compare with arguments flipped; no arithmetic.
-- negate performs an actual integer negation on every element before each comparison.

-- if asc == True
--   then
--     sortOn (.unix) items
--   else
--     sortOn (negate . (.unix)) items

-- demo2 :: IO [Migration]
-- demo2 = do
--   files <- sqlFiles LoPg -- montebello
--   let result = catMaybes $ map (unixtimeCommentSql LoPg) files
--   pure $ sortMigs True result

-- merged = sortOn (Down . (. tm)) (concat lists)
-- O(N log N), one pass

-- mergeBy :: (a -> Int) -> [a] -> [a] -> [a]
-- mergeBy _ []     ys  = ys
-- mergeBy _ xs     []  = xs
-- mergeBy f (x:xs) (y:ys)
--   | f x <= f y = x : mergeBy f xs (y:ys)
--   | otherwise  = y : mergeBy f (x:xs) ys
--
-- -- Both lists sorted ascending by tm
-- merged = mergeBy (. tm) listA listB
--
-- -- If the lists are unsorted, concatenate then sort:
-- merged = sortOn (Down . (. tm)) (listA ++ ys)
--
