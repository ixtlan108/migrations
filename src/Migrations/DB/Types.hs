{-# LANGUAGE DeriveAnyClass #-}

module Migrations.Types where

import Data.Csv (FromRecord (parseRecord), HasHeader (..), (.!))
import Data.Text (Text)
import Database.MSSQLServer.Query (FromRow)
import GHC.Generics (Generic)

data DbMig = DbMig
  { version :: Int,
    comment :: Text
  }
  deriving (Show, Generic, FromRow)

instance FromRecord DbMig where
  parseRecord v =
    DbMig <$> v .! 0 <*> v .! 1
