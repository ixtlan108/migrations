module Migrations.Types where

import Data.Char (toUpper)
import Data.List (intercalate, isSuffixOf, sortBy)
import Data.List.Split (splitOn)
import Data.Maybe (catMaybes)
import Data.Ord (Down (..), comparing)
import Data.Time (getCurrentTime)
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory (listDirectory)
import System.FilePath (takeBaseName)
import System.IO (IOMode (..), hPutStrLn, withFile)
import Text.Printf (printf)

-- import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
-- import Data.Time.LocalTime (utcToLocalTime, getCurrentTimeZone)

ekebergvn :: FilePath
ekebergvn = "/home/rcs/opt/klaxton/PWSQLDB/database/migrations/"

montebello :: FilePath
montebello = "/Users/zeus/Projects/PWSQLDB/database/migrations/"

home :: FilePath
home = montebello -- ekebergvn -- montebello

data Location = LoPg | LoMs | LoShared | TcPg | TcMs | TcShared | InsPg | InsMs | InsShared
  deriving (Show)

data Database = Postgres | MsSql | PgTest | MsTest
  deriving (Show)

data Migration = Migration
  { unix :: Int, -- UTCTime,
    comment :: String,
    tm :: String,
    loc :: Location
  }
  deriving (Show)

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

toUnixTime :: UTCTime -> Int
toUnixTime = round . utcTimeToPOSIXSeconds

defaultUc :: Migration
defaultUc = Migration 0 "-" "-" LoPg

showUTC :: UTCTime -> String
showUTC =
  formatTime defaultTimeLocale "%Y-%m-%d %H:%M"

-- formatTime defaultTimeLocale "%a %b %e %H:%M:%S %Y"
-- formatTime defaultTimeLocale "%a %b %e %H:%M %Y"

-- let tm = posixSecondsToUTCTime (fromIntegral (read unixtime :: Integer))
--  in Just $ Migration tm comment

sqlFiles' :: FilePath -> IO [FilePath]
sqlFiles' dir = filter (".sql" `isSuffixOf`) <$> listDirectory dir

sqlFiles :: Location -> IO [FilePath]
sqlFiles loc =
  let dir = home <> locationPath loc
   in sqlFiles' dir

capitalize :: String -> String
capitalize [] = []
capitalize (c : cs) = toUpper c : cs

epochToUTC :: (Integral a) => a -> UTCTime
epochToUTC = posixSecondsToUTCTime . fromIntegral

prettyComment :: String -> String
prettyComment s =
  let tmp = capitalize s
   in intercalate " " $ splitOn "_" tmp

unixtimeCommentSql' :: Location -> [String] -> Maybe Migration
unixtimeCommentSql' loc [unixtime, comment] =
  let tm = read unixtime :: Int
      pm = prettyComment comment
      utc = epochToUTC tm
      prettyTime = showUTC utc
   in Just $ Migration tm pm prettyTime loc
unixtimeCommentSql' _ _ = Nothing

unixtimeCommentSql :: Location -> FilePath -> Maybe Migration
unixtimeCommentSql loc fp =
  let mp = takeBaseName fp
      spt = splitOn "__" mp
   in unixtimeCommentSql' loc spt

-- Down is faster — it's a newtype, so GHC erases the constructor entirely at compile time.
-- The comparison is just compare with arguments flipped; no arithmetic.
-- negate performs an actual integer negation on every element before each comparison.

sortMigs :: Bool -> [Migration] -> [Migration]
sortMigs asc items =
  if asc == True
    then
      sortBy (comparing (.unix)) items
    else
      sortBy (comparing (Down . (.unix))) items

-- if asc == True
--   then
--     sortOn (.unix) items
--   else
--     sortOn (negate . (.unix)) items

fetchMigs :: Location -> IO [Migration]
fetchMigs loc = do
  files <- sqlFiles loc
  pure $ catMaybes $ map (unixtimeCommentSql loc) files

line :: IO ()
line =
  putStrLn "------------------------------------------------------------------------------------------------------------------------"

prnLoc :: Location -> FilePath
prnLoc LoPg = "[postgres]"
prnLoc LoMs = "[mssql]"
prnLoc LoShared = "[shared]"
prnLoc TcPg = "[testcontainer/postgres]"
prnLoc TcMs = "[testcontainer/mssql]"
prnLoc TcShared = "[testcontainer/shared]"
prnLoc InsPg = "[inserts/postgres]"
prnLoc InsMs = "[inserts/mssql]"
prnLoc InsShared = "[inserts/shared]"

groupDigits :: Int -> String
groupDigits n =
  intercalate "," (map reverse (reverse (split3 (reverse (show n)))))
  where
    split3 [] = []
    split3 (a : b : c : rest) = [a, b, c] : split3 rest
    split3 rest = [reverse rest]

prnMig :: Migration -> IO ()
prnMig uc = do
  line
  printf "%-20sKey: %s tm: %s, %s\n" (prnLoc uc.loc) (groupDigits uc.unix) uc.tm uc.comment

prnMigs :: Database -> Bool -> IO ()
prnMigs db asc = do
  let locx = locationsFor db
  migs <- mapM fetchMigs locx
  let migsx = sortMigs asc $ concat migs
  mapM_ prnMig migsx
  line
  printf "Number of migs: %d\n\n" $ length migsx

migFileName :: Migration -> String
migFileName mig =
  printf "%s%s/%d__%s.sql" home (locationPath mig.loc) mig.unix mig.comment

writeMig :: Migration -> IO ()
writeMig mig =
  let fn = migFileName mig
   in withFile fn WriteMode $ \h -> do
        hPutStrLn h $ printf "--- new migration %s ---\n" mig.tm
        hPutStrLn h $ printf "insert into art.migrations (version,comment) values (%d,'%s');" mig.unix (prettyComment mig.comment)

newMig :: Location -> String -> IO Migration
newMig loc comment = do
  tm <- getCurrentTime
  let unix = toUnixTime tm
  let mig = Migration unix comment (showUTC tm) loc
  pure mig

demo :: IO ()
demo =
  newMig LoPg "this_is_a_test"
    *> prnMigs Postgres True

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
