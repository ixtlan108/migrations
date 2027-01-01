{-# LANGUAGE DeriveAnyClass #-}

module Migrations.DB.Types where

-- import Data.Csv (FromRecord (parseRecord), HasHeader (..), (.!))
import Data.Csv (FromRecord (parseRecord), (.!))
import Data.Int (Int32)
import Data.Text (Text)
import Database.MSSQLServer.Query (FromRow)
import GHC.Generics (Generic)

data MsSqlMig = MsSqlMig
  { version :: Int,
    comment :: Text
  }
  deriving (Show, Generic, FromRow)

instance FromRecord MsSqlMig where
  parseRecord v =
    MsSqlMig <$> v .! 0 <*> v .! 1

data CsvMig = CsvMig
  { version :: Int,
    comment :: Text
  }
  deriving (Show)

instance FromRecord CsvMig where
  parseRecord v =
    CsvMig <$> v .! 0 <*> v .! 1

data PgMig = PgMig
  { version :: Int32,
    comment :: Text
  }
  deriving (Show)

data Mig = M1 MsSqlMig | M2 PgMig | M3 CsvMig
  deriving (Show)

getVersion :: Mig -> Int
getVersion (M1 m) = m.version
getVersion (M2 m) = fromIntegral m.version
getVersion (M3 m) = m.version

getComment :: Mig -> Text
getComment (M1 m) = m.comment
getComment (M2 m) = m.comment
getComment (M3 m) = m.comment

demo :: [Mig]
demo =
  [M3 (CsvMig 1 "A"), M2 (PgMig 3 "B")]
