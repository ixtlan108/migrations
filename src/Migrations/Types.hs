module Migrations.Types where

import Data.List (isSuffixOf)
import Data.List.Split (splitOn)
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory (listDirectory)
import System.FilePath (takeBaseName, takeFileName)

-- import Data.Time.Format (formatTime, defaultTimeLocale)
-- import Data.Time.LocalTime (utcToLocalTime, getCurrentTimeZone)

data Location = Postgres | Tcp | Inserts

data Migration = Migration
  { comment :: String,
    timestamp :: Int
  }
  deriving (Show)

data UnixComment = UnixComment
  { unix :: Integer, -- UTCTime,
    comment :: String
  }
  deriving (Show)

showUTC :: UTCTime -> String
showUTC = formatTime defaultTimeLocale "%Y-%m-%d %H:%M"

-- tsToDate :: String -> String
-- tsToDate tsStr =
--   formatTime
--     defaultTimeLocale
--     "%Y-%m-%d"
--     (posixSecondsToUTCTime (fromIntegral (read tsStr :: Integer)))
--
-- let tm = posixSecondsToUTCTime (fromIntegral (read unixtime :: Integer))
--  in Just $ UnixComment tm comment

sqlFiles :: FilePath -> IO [FilePath]
sqlFiles dir = filter (".sql" `isSuffixOf`) <$> listDirectory dir

unixtimeCommentSql' :: [String] -> Maybe UnixComment
unixtimeCommentSql' [unixtime, comment] =
  let tm = read unixtime :: Integer
   in Just $ UnixComment tm comment
unixtimeCommentSql' _ = Nothing

unixtimeCommentSql :: FilePath -> Maybe UnixComment
unixtimeCommentSql fp =
  let mp = takeBaseName fp
      spt = splitOn "__" mp
   in unixtimeCommentSql' spt

demo2 :: IO [Maybe UnixComment]
demo2 = do
  let path = "/home/rcs/opt/etradejanitor2/database/migrations/postgres"
  files <- sqlFiles path
  pure $ map unixtimeCommentSql files
