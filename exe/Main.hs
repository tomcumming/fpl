module Main (main) where

import Control.Category ((>>>))
import Control.Monad (forM_, guard)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Data.Vector.Strict qualified as V
import Fpl.Data.Bootstrap
  ( PlayerSummary (..),
    loadBootstrapData,
    psName,
    psPos,
    sdPlayers,
  )
import Fpl.Data.Fixtures (loadAllFixtures)
import Fpl.Data.TeamNames (loadTeamNames)
import Fpl.Model.Points (PointsBreakdown (..), blendSeasons, predictPointsPerMin)
import Fpl.Model.Result (TeamSummary (..), gameSummary, unTeamSummaries)
import Fpl.Types (Minutes, TeamCode, fixtSeason)

main :: IO ()
main = do
  bootStrap <- loadBootstrapData "data/player-summary"
  teams' <- loadTeamNames "data/team-names.tsv"
  let teams = teams' & M.foldMapWithKey (flip M.singleton)

  allResults <-
    loadAllFixtures teams "data/fixtures"
      <&> ( toList
              >>> mapMaybe sequence
              >>> fmap (\(f, r) -> (fixtSeason f, [(f, r)]))
              >>> M.fromListWith (flip (<>))
              >>> fmap V.fromList
          )

  let seasonSummaries = allResults <&> foldMap (uncurry gameSummary)

  ((thisSeason, bootStrapLatest), bootStrapRest) <-
    M.maxViewWithKey bootStrap
      & maybe (fail "Can't get latest season bootstrap") pure
  bootStrapLast <-
    bootStrapRest M.!? pred thisSeason
      & maybe (fail "Can't get last season bootstrap") pure
  thisSeasonTeamSummary <-
    seasonSummaries M.!? thisSeason
      & maybe (fail "Can't get this season teams") pure
  lastSeasonTeamSummary <-
    seasonSummaries M.!? pred thisSeason
      & maybe (fail "Can't get this season teams") pure

  let scoredPlayers =
        bootStrapLatest
          & sdPlayers
          & M.filter (psMins >>> (> 0))
          & M.mapWithKey
            ( \pc ps ->
                doPrediction
                  (unTeamSummaries lastSeasonTeamSummary)
                  (unTeamSummaries thisSeasonTeamSummary)
                  (sdPlayers bootStrapLast M.!? pc, ps)
            )

  [ "Player",
    "Team",
    "Pos",
    "Cost",
    "MinsLast",
    "Mins",
    "TP/C",
    "Total",
    "TotalProj",
    "Conc",
    "Scored",
    "Assists",
    "DefCon",
    "Negs"
    ]
    & T.intercalate "\t"
    & T.putStrLn

  forM_ scoredPlayers $ \((lastMins, ps), pb) -> do
    ts <-
      unTeamSummaries thisSeasonTeamSummary M.!? psTeam ps
        & maybe (fail "Can't lookup team info") pure
    let teamMinutesThisSeason :: Minutes = tsPlayed ts * 90 & realToFrac
    let playedRatio :: Double = psMins ps / teamMinutesThisSeason & realToFrac
    let cost = psCost ps
    let pb90@PointsBreakdown {..} = pb <&> (* 90)
    let totalMin = sum pb90
    let totalProj = totalMin * playedRatio
    let negatives =
          toList pb90
            & filter (< 0)
            & sum
    [ psName ps,
      teams' M.! psTeam ps & T.words & take 2 & T.unwords,
      psPos ps & T.show,
      T.show cost,
      T.show lastMins,
      psMins ps & T.show,
      totalProj & (/ realToFrac cost) & T.show,
      T.show totalMin,
      T.show totalProj,
      T.show pbConceded,
      T.show pbScored,
      T.show pbAssists,
      T.show pbDefCon,
      T.show negatives
      ]
      & T.intercalate "\t"
      & T.putStrLn

{-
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

-}

-- TODO we will need a smarter way of weighting this vs last season once this
-- season is further along.

doPrediction ::
  M.Map TeamCode TeamSummary ->
  M.Map TeamCode TeamSummary ->
  (Maybe PlayerSummary, PlayerSummary) ->
  ((Minutes, PlayerSummary), PointsBreakdown Double)
doPrediction tsLast tsCurrent (psLast, psCurrent) =
  ( (lastSeason <&> fst & sum, psCurrent),
    (psMins psCurrent, thisSeason)
      : (lastSeason & toList)
      & fmap (first realToFrac)
      & blendSeasons
      & fromMaybe (error "blendSeasons returned Nothing")
  )
  where
    lastSeason = do
      ps <- psLast
      psMins ps > 0 & guard
      TeamSummary {..} <- tsLast M.!? psTeam ps
      let expScored = realToFrac tsScored / realToFrac tsPlayed
      let expConceded = realToFrac tsConceded / realToFrac tsPlayed
      let ppm =
            predictPointsPerMin
              (expScored, expScored)
              (expConceded, expConceded)
              ps
      pure (psMins ps, ppm)
    thisSeason =
      let TeamSummary {..} = tsCurrent M.! psTeam psCurrent
          expScored = realToFrac tsScored / realToFrac tsPlayed
          expConceded = realToFrac tsConceded / realToFrac tsPlayed
       in predictPointsPerMin
            (expScored, expScored)
            (expConceded, expConceded)
            psCurrent
