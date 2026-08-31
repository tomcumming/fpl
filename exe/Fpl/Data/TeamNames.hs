-- | We have to load these from a custom file as the PL website reports scores
-- using full team names, which can differ from the 'name' field in bootstrap
-- data!
module Fpl.Data.TeamNames (loadTeamNames) where

import Control.Category ((>>>))
import Control.Monad ((>=>))
import Data.Function ((&))
import Data.Map qualified as M
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Fpl.Types (TeamCode (..))
import Text.Read (readMaybe)

loadTeamNames :: FilePath -> IO (M.Map TeamCode T.Text)
loadTeamNames =
  T.readFile
    >=> (T.lines >>> traverse parseLine)
    >=> (M.fromList >>> pure)

parseLine :: T.Text -> IO (TeamCode, T.Text)
parseLine =
  T.splitOn "\t" >>> \case
    [teamCodeStr, longName]
      | Just tci <- T.unpack teamCodeStr & readMaybe ->
          pure (TeamCode tci, longName)
    line -> "Can't parse line: " <> show line & fail
