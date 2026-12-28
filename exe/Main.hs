module Main (main) where

import Control.Category ((>>>))
import Data.Foldable (fold, forM_)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Map.Strict qualified as M
import Data.Maybe (isNothing)
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Data.Vector qualified as V
import Fpl.Data.Bootstrap
  ( loadBootstrapData,
    sdTeamIds,
  )
import Fpl.Data.Fixtures (loadFixturesFile)
import Fpl.Data.TeamNames (loadTeamNames)
import Fpl.Model.Result (Prediction (..), gameSummary, model, unTeamSummaries)
import Fpl.Types (Fixture (..), Season)
import Numeric (showFFloat)
import Statistics.Distribution.Poisson (poissonLambda)

main :: IO ()
main = do
  let season :: Season = toEnum 2026
  seasonData <-
    loadBootstrapData "data/player-summary"
      <&> (M.! season)
  teamNames <- loadTeamNames "data/team-names.tsv"
  let teamIds = sdTeamIds seasonData & M.foldMapWithKey (flip $ M.singleton)
  fixturesAndResults <- loadFixturesFile teamIds season "data/fixtures/2026.json"

  let teamSummaries =
        V.mapMaybe (\(f, mr) -> mr <&> (f,)) fixturesAndResults
          <&> uncurry gameSummary
          & fold

  let upcoming =
        V.filter (snd >>> isNothing) fixturesAndResults
          <&> (fst >>> (\f -> M.singleton (fixtGw f) (V.singleton f)))
          & M.unionsWith (<>)

  forM_ (M.assocs upcoming & take 3) $ \(gw, fs) -> do
    "Gameweek " <> T.show gw & T.putStrLn
    forM_ fs $ \Fixture {..} -> do
      let homes = unTeamSummaries teamSummaries M.! fixtHome
      let aways = unTeamSummaries teamSummaries M.! fixtAway
      let Prediction {..} = model homes aways

      [ teamNames M.! fixtHome,
        poissonLambda predHome & showFFloat (Just 2) & ($ "") & T.pack,
        poissonLambda predAway & showFFloat (Just 2) & ($ "") & T.pack,
        teamNames M.! fixtAway
        ]
        & T.intercalate "\t"
        & ("  " <>)
        & T.putStrLn
