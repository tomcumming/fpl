module Fpl.Data.TeamNames (loadTeamNames) where

import Control.Category ((>>>))
import Control.Monad ((>=>))
import Data.Function ((&))
import Data.Map qualified as M
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Fpl.Types (Team (..))

loadTeamNames :: FilePath -> IO (M.Map T.Text Team)
loadTeamNames =
  T.readFile
    >=> (T.lines >>> traverse parseLine)
    >=> (M.fromList >>> pure)

parseLine :: T.Text -> IO (T.Text, Team)
parseLine =
  T.splitOn "\t" >>> \case
    [shortName, longName] -> pure (longName, Team shortName)
    line -> "Can't parse line: " <> show line & fail
