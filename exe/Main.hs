module Main (main) where

import Control.Category ((>>>))
import Data.Bitraversable (secondA)
import Data.Foldable (fold, forM_, toList)
import Data.Function ((&))
import Data.Map.Strict qualified as M
import Data.Maybe (mapMaybe)
import Data.Sequence qualified as Seq
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Fpl.Data.Fixtures (loadAllFixtures)
import Fpl.Data.TeamNames (loadTeamNames)
import Fpl.Model.Result (Input (..), Prediction (..), TeamSummaries (unTeamSummaries), gameSummary, model)
import Fpl.Types (Fixture (..))
import Numeric (showFFloat)
import Statistics.Distribution.Poisson (poissonLambda)

showRoundedNumber :: (RealFloat a) => Int -> a -> T.Text
showRoundedNumber dps n = showFFloat (Just dps) n "" & T.pack

main :: IO ()
main = do
  teams <- loadTeamNames "data/team-names.tsv"
  allFixtures <- loadAllFixtures teams "data/fixtures"

  let frs26 = allFixtures & Seq.filter (fst >>> fixtYear >>> (== 2026))
  let lastSeasonSummaries =
        allFixtures
          & toList
          & filter (fst >>> fixtYear >>> (== pred 2026))
          & mapMaybe (secondA id)
          & foldMap (uncurry gameSummary)
  let thisSeasonSummaries =
        frs26
          & toList
          & mapMaybe (secondA id)
          & foldMap (uncurry gameSummary)
  let thisSeasonUpcoming =
        frs26
          & toList
          & mapMaybe
            ( \case
                (f, Nothing) -> Just f
                _ -> Nothing
            )

  forM_ thisSeasonUpcoming $ \f -> do
    let mkInput t =
          Input
            { inpCurrentSeason = unTeamSummaries thisSeasonSummaries M.!? t & fold,
              inpLastSeason = unTeamSummaries lastSeasonSummaries M.!? t
            }

    let inputHome = fixtHome f & mkInput
    let inputAway = fixtAway f & mkInput

    let Prediction {..} = model inputHome inputAway
    [ fixtGw f & T.show,
      fixtHome f & T.show,
      poissonLambda predHome & showRoundedNumber 2,
      poissonLambda predAway & showRoundedNumber 2,
      fixtAway f & T.show
      ]
      & T.intercalate "\t"
      & T.putStrLn
