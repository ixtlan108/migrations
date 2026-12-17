{-# LANGUAGE ApplicativeDo #-}

module Main (main) where

import Migrations.Types (Database (..), Location (..), Site (..))
import qualified Migrations.Types as T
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

siteReader :: ReadM Site
siteReader = eitherReader $ \s -> case s of
  "m" -> Right Montebello
  "e" -> Right Ekebergvn
  _ -> Left "Invalid site option"

siteOpt :: Parser Site
siteOpt = option siteReader (long "site" <> metavar "m (Montebello) | e (Ekebergvn)" <> help "Site")

-- newtype Comment = Comment String

data Options = Options
  { newMig :: Bool,
    comment :: Maybe String,
    loc :: Maybe Location,
    db :: Maybe Database,
    site :: Site
    -- ascending :: Bool
  }

optsParser :: Parser Options
optsParser =
  Options
    <$> switch (long "newmig" <> short 'q' <> help "If true -> new migration (loc and comment are mandatory). Otherwise db is mandatory.")
    <*> optional (strOption (long "comment" <> short 'c' <> metavar "COMMENT" <> help "New migration commment"))
    <*> optional locOpt
    <*> optional dbOpt
    <*> siteOpt

-- <$> strOption (long "hello" <> metavar "TARGET" <> help "Greeting target")
-- <*> option auto (long "level" <> short 'n' <> value 1 <> showDefault <> metavar "INT")

main :: IO ()
main =
  execParser info' >>= \opt ->
    if opt.newMig == True
      then
        runNewMigration opt.loc opt.comment
      else
        runPrnMigs opt.db
  where
    info' =
      info
        (optsParser <**> helper)
        (fullDesc <> progDesc "Database migrations")

runNewMigration :: Maybe Location -> Maybe String -> IO ()
runNewMigration (Just loc) (Just comment) =
  (putStrLn $ "runNewMigration: " <> show loc <> ", " <> show comment)
    >> T.newMig loc comment
    >>= T.writeMig
runNewMigration _ _ =
  putStrLn "Missing options for runNewMigration "

runPrnMigs :: Maybe Database -> IO ()
runPrnMigs (Just db) =
  ( putStrLn $
      "runPrnMigs: " <> show db
  )
    >> T.prnMigs db True
runPrnMigs _ =
  putStrLn "Missing database for runPrnMigs"
