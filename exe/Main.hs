module Main (main) where

import Control.Category ((>>>))
import Control.Monad (replicateM)
import Data.Bifunctor (second)
import Data.Foldable (fold, forM_)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Monoid (Sum (..), getSum)
import Data.Random (RVar, randomElement, runRVar)
import Data.Random.Distribution.Poisson (poisson)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Data.Vector qualified as V
import Fpl.Data.Bootstrap
  ( PlayerSummary (..),
    loadBootstrapData,
    psMins,
    psTeam,
    sdPlayerIds,
    sdPlayers,
    sdTeamIds,
  )
import Fpl.Data.Fixtures (loadFixturesFile)
import Fpl.Data.GameWeeks qualified as GameWeeks
import Fpl.Data.TeamNames (loadTeamNames)
import Fpl.Model.Points (predictPoints)
import Fpl.Model.Result (Poisson, Prediction (..), gameSummary, model, poissonLambda, tsPlayed, tsScored, unTeamSummaries)
import Fpl.Types (Fixture (..), Season)
import Numeric (showFFloat)
import System.Random.Stateful (mkStdGen, runStateGen_)

showFloat2 :: (RealFloat a) => a -> T.Text
showFloat2 n = showFFloat (Just 2) n "" & T.pack

poissonVar :: Poisson -> RVar Int
poissonVar = poissonLambda >>> poisson

main :: IO ()
main = do
  let season :: Season = toEnum 2026
  seasonData <-
    loadBootstrapData "data/player-summary"
      <&> (M.! season)
  teamNames <- loadTeamNames "data/team-names.tsv"
  let teamIds = sdTeamIds seasonData & M.foldMapWithKey (flip $ M.singleton)
  fixturesAndResults <- loadFixturesFile teamIds season "data/fixtures/2026.json"

  gwd <- GameWeeks.loadSeason (sdPlayerIds seasonData) "data/gws" season

  let teamSummaries =
        V.mapMaybe (\(f, mr) -> mr <&> (f,)) fixturesAndResults
          <&> uncurry gameSummary
          & fold

  let upcoming =
        V.filter (snd >>> isNothing) fixturesAndResults
          <&> (fst >>> (\f -> M.singleton (fixtGw f) (V.singleton f)))
          & M.unionsWith (<>)

  let players =
        sdPlayers seasonData
          & M.filter havePlayed

  let last3gws =
        V.filter (snd >>> isJust) fixturesAndResults
          <&> (fst >>> fixtGw)
          & V.toList
          & S.fromList
          & S.toDescList
          & take 3

  let lastMinutes pid =
        foldMap
          ( (gwd M.!?)
              >>> (>>= (GameWeeks.gwdPlayers >>> (M.!? pid)))
              >>> fromMaybe [0]
          )
          last3gws

  let minutesModel pid = lastMinutes pid & randomElement

  let sims = 1_000

  let doEP pid ownSumm (ownPred, opPred) ps =
        let ownRate =
              realToFrac (tsScored ownSumm)
                / realToFrac (tsPlayed ownSumm)
            eps =
              predictPoints
                (poissonLambda ownPred / ownRate)
                (poissonVar opPred <&> fromIntegral)
                (minutesModel pid)
                ps
                & replicateM sims
                & runRVar
                & runStateGen_ (mkStdGen 0)
                & fmap (sum >>> realToFrac)
         in sum eps / realToFrac sims

  let doFixture pid ps Fixture {..} =
        let homeSumm = unTeamSummaries teamSummaries M.! fixtHome
            awaySumm = unTeamSummaries teamSummaries M.! fixtAway
            Prediction {..} = model homeSumm awaySumm
         in if
              | psTeam ps == fixtHome -> doEP pid homeSumm (predHome, predAway) ps
              | psTeam ps == fixtAway -> doEP pid awaySumm (predAway, predHome) ps
              | otherwise -> 0 :: Double

  let doPlayer pid ps =
        M.assocs upcoming
          & take 5
          & fmap (second (foldMap (doFixture pid ps >>> Sum) >>> getSum))
          & M.fromList
          & (ps,)

  let eps = M.mapWithKey doPlayer players

  let allGws = M.assocs upcoming & take 5 & foldMap (fst >>> S.singleton)

  forM_ eps $ \(PlayerSummary {..}, gws) -> do
    let scores =
          S.toAscList allGws
            <&> ((gws M.!?) >>> maybe "NA" (showFloat2))
    [ psName,
      teamNames M.! psTeam,
      T.show psCost,
      round psMins & T.show @Int,
      T.show psPos
      ]
      <> scores
      <> ["", sum gws / realToFrac (M.size gws) & showFloat2]
      & T.intercalate "\t"
      & T.putStrLn

havePlayed :: PlayerSummary -> Bool
havePlayed = psMins >>> (>= 90)

-- forM_ (M.assocs upcoming & take 10) $ \(gw, fs) -> do
--   "Gameweek " <> T.show gw & T.putStrLn
--   forM_ fs $ \Fixture {..} -> do
--     let homes = unTeamSummaries teamSummaries M.! fixtHome
--     let aways = unTeamSummaries teamSummaries M.! fixtAway
--     let Prediction {..} = model homes aways

--     [ teamNames M.! fixtHome,
--       poissonLambda predHome & showFFloat (Just 2) & ($ "") & T.pack,
--       poissonLambda predAway & showFFloat (Just 2) & ($ "") & T.pack,
--       teamNames M.! fixtAway
--       ]
--       & T.intercalate "\t"
--       & ("  " <>)
--       & T.putStrLn
