{-# LANGUAGE ApplicativeDo #-}

module Main (main) where

import Control.Monad.Reader (runReaderT)
import qualified Migrations.Db as DB
import qualified Migrations.Migs as M
import Migrations.Types (Database (..), Env (..), Env2 (..), Location (..), Site (..))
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
  "v" -> Right HarborView
  "m" -> Right Montebello
  "e" -> Right Ekebergvn
  _ -> Left "Invalid site option"

siteOpt :: Parser Site
siteOpt = option siteReader (long "site" <> metavar "v (HarborView) | m (Montebello) | e (Ekebergvn)" <> help "Site")

-- newtype Comment = Comment String
data Action = PrintMigrations | NewMigration | CheckMigrations
  deriving (Show)

actionReader :: ReadM Action
actionReader = eitherReader $ \s -> case s of
  "prn" -> Right PrintMigrations
  "new" -> Right NewMigration
  "ch" -> Right CheckMigrations
  _ -> Left "Invalid database option"

actionOpt :: Parser Action
actionOpt = option actionReader (long "act" <> metavar "prn (Print migrations) | new (New migration) | ch (Check migrations)" <> help "Action")

data Options = Options
  { action :: Action,
    comment :: Maybe String,
    loc :: Maybe Location,
    db :: Maybe Database,
    site :: Site,
    fetchLatestDbMigs :: Bool
  }

optsParser :: Parser Options
optsParser =
  Options
    -- <$> switch (long "newmig" <> short 'q' <> help "If true -> new migration (loc and comment are mandatory). Otherwise db is mandatory.")
    <$> actionOpt
    <*> optional (strOption (long "comment" <> short 'c' <> metavar "COMMENT" <> help "New migration commment"))
    <*> optional locOpt
    <*> optional dbOpt
    <*> siteOpt
    <*> switch (long "dbmigs" <> short 'm' <> help "If true, fetch current migrations from database. Only actual with: --act == ch")

-- <$> strOption (long "hello" <> metavar "TARGET" <> help "Greeting target")
-- <*> option auto (long "level" <> short 'n' <> value 1 <> showDefault <> metavar "INT")

-- demo :: IO ()
-- demo =
--   runReaderT (M.prnMigs2 (T.locationsFor MsSql) True) (Env Ekebergvn)

main :: IO ()
main =
  execParser info' >>= \opt ->
    case opt.action of
      PrintMigrations -> runPrnMigs opt.db opt.site
      NewMigration -> runNewMigration opt.loc opt.comment opt.site
      CheckMigrations ->
        runCheckMigrations opt.fetchLatestDbMigs opt.db opt.site
  where
    info' =
      info
        (optsParser <**> helper)
        (fullDesc <> progDesc "Database migrations")

-- fetchLatestMigs :: Bool -> Maybe Database -> Site -> IO ()
-- fetchLatestMigs doFetch db site =
--   if doFetch == True
--     then case db of
--       Nothing ->
--         putStrLn "Missing database for fetchLatestMigs"
--       Just db1 ->
--         runReaderT DB.writeDbMigsToCsv (Env2 site db1)
--     else
--       pure ()

-- demo :: IO ()
-- demo =
--   fetchLatestMigs True (Just MsSql) Ekebergvn

runCheckMigrations :: Bool -> Maybe Database -> Site -> IO ()
runCheckMigrations fetchLatestMigs (Just db) site =
  pure ()
runCheckMigrations _ Nothing _ =
  pure ()

runNewMigration :: Maybe Location -> Maybe String -> Site -> IO ()
runNewMigration (Just loc) (Just comment) site =
  (putStrLn $ "runNewMigration: " <> show loc <> ", " <> show comment)
    >> M.newMig loc comment
    >>= \nm ->
      runReaderT (M.writeMig nm) (Env site)
runNewMigration _ _ _ =
  putStrLn "Missing options for runNewMigration"

runPrnMigs :: Maybe Database -> Site -> IO ()
runPrnMigs (Just db) site =
  ( putStrLn $
      "runPrnMigs: " <> show db
  )
    >> runReaderT (M.prnMigs (T.locationsFor db) True) (Env site)
runPrnMigs _ _ =
  putStrLn "Missing database for runPrnMigs"

-- createNewMig :: Maybe Location -> Maybe String -> IO (Maybe Migration)
-- createNewMig (Just loc) (Just comment) =
--   M.newMig loc comment >>= \result -> pure $ Just result
-- createNewMig _ _ =
--   pure Nothing
