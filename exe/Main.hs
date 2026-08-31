module Main (main) where

import Control.Category ((>>>))
import Control.Monad (forM_, guard)
import Data.Foldable (toList)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Map.Strict qualified as M
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Fpl.Data.Bootstrap
  ( PlayerSummary (..),
    bdSeasons,
    loadBootstrapData,
    psName,
    psPos,
    sdPlayers,
  )
import Fpl.Data.Fixtures (loadAllFixtures)
import Fpl.Data.TeamNames (loadTeamNames)
import Fpl.Model.Points (PointsBreakdown (..), predictPointsPerMin)
import Fpl.Model.Result (TeamSummary (..), gameSummary, unTeamSummaries)
import Fpl.Types (TeamCode, fixtSeason)

main :: IO ()
main = do
  bootStrap <- loadBootstrapData "data/player-summary"
  teams' <- loadTeamNames "data/team-names.tsv"
  let teams = teams' & M.foldMapWithKey (flip M.singleton)

  allFixtures <-
    loadAllFixtures teams "data/fixtures"
      <&> toList
      <&> mapMaybe
        ( \(fixt, mres) -> do
            res <- mres
            fixtSeason fixt == toEnum 2025 & guard
            pure (fixt, res)
        )

  let teamSummaries =
        foldMap (uncurry gameSummary) allFixtures
          & unTeamSummaries

  let allPlayers =
        M.intersectionWith
          (,)
          (bdSeasons bootStrap M.! toEnum 2025 & sdPlayers)
          (bdSeasons bootStrap M.! toEnum 2026 & sdPlayers)

  let scoredPlayers =
        allPlayers
          <&> doPrediction teamSummaries
          & M.filter (fst >>> fst >>> psMins >>> (>= 900))

  [ "Player",
    "Team",
    "Pos",
    "Cost",
    "Mins",
    "T/C",
    "Total",
    "Conc",
    "Scored",
    "Assists",
    "DefCon",
    "Negs"
    ]
    & T.intercalate "\t"
    & T.putStrLn

  forM_ scoredPlayers $ \((ps25, ps26), pb) -> do
    let cost = psCost ps26
    let pb90@PointsBreakdown {..} = pb <&> (* 90)
    let totalMin = sum pb90
    let negatives =
          toList pb90
            & filter (< 0)
            & sum
    [ psName ps25,
      teams' M.! psTeam ps26 & T.words & take 2 & T.unwords,
      psPos ps25 & T.show,
      T.show cost,
      psMins ps25 & T.show,
      totalMin & (/ realToFrac cost) & T.show,
      T.show totalMin,
      T.show pbConceded,
      T.show pbScored,
      T.show pbAssists,
      T.show pbDefCon,
      T.show negatives
      ]
      & T.intercalate "\t"
      & T.putStrLn

doPrediction ::
  M.Map TeamCode TeamSummary ->
  (PlayerSummary, PlayerSummary) ->
  ((PlayerSummary, PlayerSummary), PointsBreakdown Double)
doPrediction tss (ps25, ps26) =
  ( (ps25, ps26),
    predictPointsPerMin (expScored, expScored) (expConceded, expConceded) ps25
  )
  where
    TeamSummary {..} = tss M.! psTeam ps25
    expScored = realToFrac tsScored / realToFrac tsPlayed
    expConceded = realToFrac tsConceded / realToFrac tsPlayed
