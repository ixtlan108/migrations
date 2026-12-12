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
dbOpt = option dbReader (long "db" <> metavar "pg|ms|tpg|tms")

locReader :: ReadM Location
locReader = eitherReader $ \s -> case s of
  "lpg" -> Right LoPg
  "lms" -> Right LoMs
  "lsh" -> Right LoShared
  "ltpg" -> Right TcPg
  "ltms" -> Right TcMs
  "ltsh" -> Right TcShared
  "lipg" -> Right InsPg
  "lims" -> Right InsMs
  "lish" -> Right InsShared
  _ -> Left "Invalid location option"

locOpt :: Parser Location
locOpt = option locReader (long "loc" <> metavar "lpg|lms|lsh|ltpg|ltms|ltsh|lipg|lims|lish")

data Options = Options
  { hello :: String,
    quiet :: Bool,
    level :: Int,
    loc :: Maybe Location,
    db :: Maybe Database
  }

optsParser :: Parser Options
optsParser =
  Options
    <$> strOption (long "hello" <> metavar "TARGET" <> help "Greeting target")
    <*> switch (long "quiet" <> short 'q' <> help "Be quiet")
    <*> option auto (long "level" <> short 'n' <> value 1 <> showDefault <> metavar "INT")
    <*> optional locOpt
    <*> optional dbOpt

main :: IO ()
main =
  execParser info' >>= \(Options h q n loc db) ->
    putStrLn $ if q then "" else "Hello, " ++ h ++ replicate n '!' ++ " " ++ (show loc) ++ " " ++ (show db)
  where
    info' =
      info
        (optsParser <**> helper)
        (fullDesc <> progDesc "Database migrations")
