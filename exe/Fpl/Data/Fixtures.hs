module Fpl.Data.Fixtures
  ( loadAllFixtures,
    loadFixturesFile,
  )
where

import Control.Category ((>>>))
import Control.Monad ((>=>))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Foldable (fold)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Map qualified as M
import Data.Vector qualified as V
import Fpl.Types
  ( Fixture (..),
    Result (..),
    Season,
    TeamCode,
    TeamId,
  )
import System.Directory (listDirectory)
import System.FilePath (takeBaseName, (</>))
import Text.Read (readEither)

loadAllFixtures ::
  M.Map TeamId TeamCode ->
  FilePath ->
  IO (V.Vector (Fixture, Maybe Result))
loadAllFixtures teams dir =
  listDirectory dir
    >>= (traverse loadYear >=> (fold >>> pure))
  where
    loadYear path = do
      season <-
        takeBaseName path
          & (readEither >>> either (fileNameError path >>> fail) pure)
      loadFixturesFile teams season (dir </> path)

    fileNameError fn msg =
      "Failed to read year from filename: "
        <> show fn
        <> " - "
        <> msg

loadFixturesFile ::
  M.Map TeamId TeamCode ->
  Season ->
  FilePath ->
  IO (V.Vector (Fixture, Maybe Result))
loadFixturesFile teams season path = do
  Aeson.eitherDecodeFileStrict path
    >>= ( (>>= Aeson.parseEither (parseFixturesFile teams season))
            >>> either fail pure
        )

parseFixturesFile ::
  M.Map TeamId TeamCode ->
  Season ->
  Aeson.Value ->
  Aeson.Parser (V.Vector (Fixture, Maybe Result))
parseFixturesFile teams season =
  traverse (parseRow teams season)
    & Aeson.withArray "root"

parseRow ::
  M.Map TeamId TeamCode ->
  Season ->
  Aeson.Value ->
  Aeson.Parser (Fixture, Maybe Result)
parseRow teams fixtSeason = Aeson.withObject "fixture" $ \v -> do
  fixtGw <- v Aeson..: "event" <&> toEnum
  fixtHome <- v Aeson..: "team_h" >>= (toEnum >>> lookupTeamCode)
  fixtAway <- v Aeson..: "team_a" >>= (toEnum >>> lookupTeamCode)

  hScore <- v Aeson..:? "team_h_score"
  aScore <- v Aeson..:? "team_a_score"
  let result = Result <$> hScore <*> aScore

  pure (Fixture {..}, result)
  where
    lookupTeamCode :: TeamId -> Aeson.Parser TeamCode
    lookupTeamCode =
      (teams M.!?)
        >>> maybe (fail "Can't lookup TeamCode from TeamId!") pure
