{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE DeriveGeneric #-}

module API.Types where

import Data.Aeson (ToJSON, FromJSON)
import Data.Text (Text)
import GHC.Generics (Generic)

data CityDTO = CityDTO {
    cityId :: Text,
    name :: Text,
    state :: Text,
    latitude :: Maybe Double,
    longitude :: Maybe Double
} deriving (Generic, Show)

instance ToJSON CityDTO
instance FromJSON CityDTO

data TeamDTO = TeamDTO {
    teamId :: Text,
    name :: Text,
    cityId :: Text,
    primaryColor :: Text,
    secondaryColor :: Text
} deriving (Generic, Show)

instance ToJSON TeamDTO
instance FromJSON TeamDTO

data ChampionshipDTO = ChampionshipDTO {
    championshipId :: Text,
    name :: Text,
    sport :: Text,
    format :: Text,
    status :: Text,
    teamIds :: [Text],
    numberOfGroups :: Maybe Int,
    winnerId :: Maybe Text
} deriving (Generic, Show)

instance ToJSON ChampionshipDTO
instance FromJSON ChampionshipDTO

data MatchDTO = MatchDTO {
    matchId :: Text,
    championshipId :: Text,
    homeTeamId :: Text,
    awayTeamId :: Text,
    homeScore :: Maybe Int,
    awayScore :: Maybe Int,
    status :: Text,
    round :: Int,
    group :: Maybe Text,
    phase :: Text,
    matchNumber :: Int,
    venue :: Maybe Text
} deriving (Generic, Show)

instance ToJSON MatchDTO
instance FromJSON MatchDTO

data GenerateMatchesRequest = GenerateMatchesRequest {
    championshipId :: Text,
    startDate :: (Int, Int, Int),
    intervalDays :: Int,
    cities :: [CityDTO],
    roundType :: Maybe Text  -- "single" ou "double" (turno único ou turno e returno)
} deriving (Generic, Show)

instance ToJSON GenerateMatchesRequest
instance FromJSON GenerateMatchesRequest

data UpdateMatchScoreRequest = UpdateMatchScoreRequest {
    homeScore :: Maybe Int,
    awayScore :: Maybe Int,
    status :: Text
} deriving (Generic, Show)

instance ToJSON UpdateMatchScoreRequest
instance FromJSON UpdateMatchScoreRequest

data StandingDTO = StandingDTO {
    teamId :: Text,
    played :: Int,
    won :: Int,
    drawn :: Int,
    lost :: Int,
    goalsFor :: Int,
    goalsAgainst :: Int,
    goalDifference :: Int,
    points :: Int
} deriving (Generic, Show)

instance ToJSON StandingDTO
instance FromJSON StandingDTO

