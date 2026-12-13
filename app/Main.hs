{-# LANGUAGE ApplicativeDo #-}

module Main (main) where

import Migrations.Types (Database (..), Location (..))
import Options.Applicative

dbReader :: ReadM Database
dbReader = eitherReader $ \s -> case s of
  "pg" -> Right Postgres
  "ms" -> Right MsSql
  "tpg" -> Right PgTest
  "tms" -> Right MsTest
  _ -> Left "Invalid database option"

dbOpt :: Parser Database
dbOpt = option dbReader (long "db" <> metavar "pg|ms|tpg|tms" <> help "Database")

locReader :: ReadM Location
locReader = eitherReader $ \s -> case s of
  "pg" -> Right LoPg
  "ms" -> Right LoMs
  "sh" -> Right LoShared
  "tpg" -> Right TcPg
  "tms" -> Right TcMs
  "tsh" -> Right TcShared
  "ipg" -> Right InsPg
  "ims" -> Right InsMs
  "ish" -> Right InsShared
  _ -> Left "Invalid location option"

locOpt :: Parser Location
locOpt = option locReader (long "loc" <> metavar "pg|ms|sh|tpg|tms|tsh|ipg|ims|ish" <> help "Location")

data Options = Options
  { newMig :: Bool,
    comment :: Maybe String,
    loc :: Maybe Location,
    db :: Maybe Database
  }

optsParser :: Parser Options
optsParser =
  Options
    <$> switch (long "newmig" <> short 'q' <> help "If true -> new migration (loc and comment are mandatory). Otherwise db is mandatory.")
    <*> optional (strOption (long "comment" <> short 'c' <> metavar "COMMENT" <> help "New migration commment"))
    <*> optional locOpt
    <*> optional dbOpt

-- <$> strOption (long "hello" <> metavar "TARGET" <> help "Greeting target")
-- <*> option auto (long "level" <> short 'n' <> value 1 <> showDefault <> metavar "INT")

main :: IO ()
main =
  execParser info' >>= \(Options newMig comment loc db) ->
    putStrLn $ if newMig then "New migrations" else "Print migrations"
  where
    info' =
      info
        (optsParser <**> helper)
        (fullDesc <> progDesc "Database migrations")
