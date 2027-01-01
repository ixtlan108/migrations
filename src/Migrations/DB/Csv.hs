module Migrations.DB.Csv where

import qualified Data.ByteString.Lazy as BL
import Data.Char (ord)
import Data.Csv (HasHeader (..))
import qualified Data.Csv as Csv
import Data.Vector (Vector)
import Migrations.DB.Types (CsvMig (..))

fetch :: IO (Either String (Vector CsvMig))
fetch = do
  let opts = Csv.defaultDecodeOptions {Csv.decDelimiter = fromIntegral (ord ';')}
  csvData <- BL.readFile "/Users/zeus/Projects/tmp/.ds_ax/etradejanitor2/haskell/migrations/photo_riga_2.csv"
  case Csv.decodeWith opts HasHeader csvData of
    Left err ->
      pure $ Left $ "Error decoding CSV: " ++ err
    Right records ->
      pure $ Right records
