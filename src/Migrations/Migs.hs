module Migrations.Migs where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask)
import Data.Char (toUpper)
import Data.List (intercalate, isSuffixOf, sortBy)
import Data.List.Split (splitOn)
import Data.Maybe (catMaybes)
import Data.Ord (Down (..), comparing)
import Data.Time (getCurrentTime)
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Migrations.Types (Env (..), Location (..), Migration (..))
import qualified Migrations.Types as T
import System.Directory (listDirectory)
import System.FilePath (takeBaseName)
import System.IO (IOMode (..), hPutStrLn, withFile)
import Text.Printf (printf)

toUnixTime :: UTCTime -> Int
toUnixTime = round . utcTimeToPOSIXSeconds

defaultUc :: Migration
defaultUc = Migration 0 "-" "-" LoPg

showUTC :: UTCTime -> String
showUTC =
  formatTime defaultTimeLocale "%Y-%m-%d %H:%M"

-- sqlFiles' :: FilePath -> IO [FilePath]
-- sqlFiles' dir = filter (".sql" `isSuffixOf`) <$> listDirectory dir
--
-- sqlFiles :: Location -> IO [FilePath]
-- sqlFiles loc =
--   let dir = T.home <> T.locationPath loc
--    in sqlFiles' dir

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

groupDigits :: Int -> String
groupDigits n =
  intercalate "," (map reverse (reverse (split3 (reverse (show n)))))
  where
    split3 [] = []
    split3 (a : b : c : rest) = [a, b, c] : split3 rest
    split3 rest = [reverse rest]

sortMigs :: Bool -> [Migration] -> [Migration]
sortMigs asc items =
  if asc == True
    then
      sortBy (comparing (.unix)) items
    else
      sortBy (comparing (Down . (.unix))) items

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

-- fetchMigs :: Location -> IO [Migration]
-- fetchMigs loc = do
--   files <- sqlFiles loc
--   pure $ catMaybes $ map (unixtimeCommentSql loc) files

--
-- prnMigs :: [Location] -> Bool -> IO ()
-- prnMigs locs asc = do
--   migs <- mapM fetchMigs locs
--   let migsx = sortMigs asc $ concat migs
--   mapM_ prnMig migsx
--   line
--   printf "Number of migs: %d\n\n" $ length migsx

sqlFiles' :: FilePath -> IO [FilePath]
sqlFiles' dir = filter (".sql" `isSuffixOf`) <$> listDirectory dir

sqlFiles :: Location -> ReaderT Env IO [FilePath]
sqlFiles loc =
  ask >>= \env ->
    let dir = (T.home env.site) <> T.locationPath loc
     in liftIO (sqlFiles' dir)

prnMig :: Migration -> IO ()
prnMig uc = do
  line
  printf "%-20sKey: %s tm: %s, %s\n" (prnLoc uc.loc) (groupDigits uc.unix) uc.tm uc.comment

fetchMigs :: Location -> ReaderT Env IO [Migration]
fetchMigs loc =
  sqlFiles loc >>= \files ->
    pure $ catMaybes $ map (unixtimeCommentSql loc) files

prnMigs :: [Location] -> Bool -> ReaderT Env IO ()
prnMigs locs asc =
  mapM fetchMigs locs >>= \migs ->
    let migsx = sortMigs asc $ concat migs
     in liftIO $ do
          mapM_ prnMig migsx
          line
          printf "Number of migs: %d\n\n" $ length migsx

----------------------------------------------------

migFileName :: Migration -> ReaderT Env IO String
migFileName mig =
  ask >>= \env ->
    pure $ printf "%s%s/%d__%s.sql" (T.home env.site) (T.locationPath mig.loc) mig.unix mig.comment

writeMig :: Migration -> ReaderT Env IO ()
writeMig mig =
  migFileName mig >>= \fn ->
    liftIO $
      withFile fn WriteMode $ \h -> do
        hPutStrLn h $ printf "--- new migration %s ---\n" mig.tm
        hPutStrLn h $ printf "insert into art.migrations (version,comment) values (%d,'%s');" mig.unix (prettyComment mig.comment)

newMig :: Location -> String -> IO Migration
newMig loc comment = do
  tm <- getCurrentTime
  let unix = toUnixTime tm
  let mig = Migration unix comment (showUTC tm) loc
  pure mig

----------------------------------------------------
