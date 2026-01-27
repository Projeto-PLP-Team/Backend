{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}

module API.Server where

import Servant
import Network.Wai.Middleware.Cors (cors, CorsResourcePolicy(..))
import Data.CaseInsensitive (mk)
import qualified Data.ByteString.Char8 as BS
import API.Types
import API.Handlers
import Database.Queries
import Control.Monad.IO.Class
import Data.Text (pack)

type API = "api" :> (
    "cities" :> (
        Get '[JSON] [CityDTO] :<|>
        ReqBody '[JSON] CityDTO :> Post '[JSON] CityDTO :<|>
        Capture "cityId" String :> Delete '[JSON] ()
    ) :<|>
    "teams" :> (
        Get '[JSON] [TeamDTO] :<|>
        ReqBody '[JSON] TeamDTO :> Post '[JSON] TeamDTO :<|>
        Capture "teamId" String :> Delete '[JSON] ()
    ) :<|>
    "championships" :> (
        Get '[JSON] [ChampionshipDTO] :<|>
        ReqBody '[JSON] ChampionshipDTO :> Post '[JSON] ChampionshipDTO
    ) :<|>
    "matches" :> (
        Capture "championshipId" String :> Get '[JSON] [MatchDTO] :<|>
        ReqBody '[JSON] GenerateMatchesRequest :> Post '[JSON] [MatchDTO] :<|>
        Capture "championshipId" String :> Capture "matchId" String :> ReqBody '[JSON] UpdateMatchScoreRequest :> Put '[JSON] MatchDTO
    ))

api :: Proxy API
api = Proxy

server :: Server API
server = 
    (getCitiesHandler :<|> createCityHandler :<|> deleteCityHandler) :<|>
    (getTeamsHandler :<|> createTeamHandler :<|> deleteTeamHandler) :<|>
    (getChampionshipsHandler :<|> createChampionshipHandler) :<|>
    (getMatchesHandler :<|> generateMatchesHandler :<|> updateMatchScoreHandler)

getCitiesHandler :: Handler [CityDTO]
getCitiesHandler = liftIO $ do
    conn <- getConnection
    citiesData <- getCities conn
    return $ map (\(cid, n, s, lat, lng) -> 
        CityDTO cid n s lat lng) citiesData

createCityHandler :: CityDTO -> Handler CityDTO
createCityHandler city@(CityDTO cid n s lat lng) = liftIO $ do
    conn <- getConnection
    saveCity conn cid n s lat lng
    return city

deleteCityHandler :: String -> Handler ()
deleteCityHandler cityIdStr = liftIO $ do
    conn <- getConnection
    deleteCity conn (pack cityIdStr)
    return ()

getTeamsHandler :: Handler [TeamDTO]
getTeamsHandler = liftIO $ do
    conn <- getConnection
    teamsData <- getTeams conn
    return $ map (\(tid, tn, cid, pc, sc) ->
        TeamDTO tid tn cid pc sc) teamsData

createTeamHandler :: TeamDTO -> Handler TeamDTO
createTeamHandler team@(TeamDTO tid n cid pc sc) = liftIO $ do
    conn <- getConnection
    saveTeam conn tid n cid pc sc
    return team

deleteTeamHandler :: String -> Handler ()
deleteTeamHandler teamIdStr = liftIO $ do
    conn <- getConnection
    deleteTeam conn (pack teamIdStr)
    return ()

getChampionshipsHandler :: Handler [ChampionshipDTO]
getChampionshipsHandler = liftIO $ return []

getMatchesHandler :: String -> Handler [MatchDTO]
getMatchesHandler champId = liftIO $ do
    conn <- getConnection
    matchesData <- getMatches conn (pack champId)
    return $ map (\(mid, home, away, hs, as, st, rn, gn, ph, mn, vn) ->
        MatchDTO mid (pack champId) home away hs as st rn gn ph mn vn) matchesData

updateMatchScoreHandler :: String -> String -> UpdateMatchScoreRequest -> Handler MatchDTO
updateMatchScoreHandler champId matchIdStr (UpdateMatchScoreRequest reqHomeScore reqAwayScore reqStatus) = liftIO $ do
    conn <- getConnection
    updateMatch conn (pack champId) (pack matchIdStr) reqHomeScore reqAwayScore reqStatus
    matchData <- getMatchByChampionshipAndId conn (pack champId) (pack matchIdStr)
    case matchData of
        Just (mid, home, away, hs, as, st, rn, gn, ph, mn, vn) ->
            return $ MatchDTO mid (pack champId) home away hs as st rn gn ph mn vn
        Nothing ->
            return $ MatchDTO (pack matchIdStr) (pack champId) (pack "") (pack "") reqHomeScore reqAwayScore reqStatus 1 Nothing (pack "league") 1 Nothing

createChampionshipHandler :: ChampionshipDTO -> Handler ChampionshipDTO
createChampionshipHandler champ@(ChampionshipDTO cid n sp fmt st tids ng _) = liftIO $ do
    conn <- getConnection
    saveChampionship conn cid n sp fmt st ng
    saveChampionshipTeams conn cid tids
    return champ

corsPolicy :: CorsResourcePolicy
corsPolicy = CorsResourcePolicy {
    corsOrigins = Nothing,
    corsMethods = map BS.pack ["GET", "POST", "PUT", "DELETE", "OPTIONS"],
    corsRequestHeaders = [mk (BS.pack "Content-Type")],
    corsExposedHeaders = Nothing,
    corsMaxAge = Nothing,
    corsVaryOrigin = False,
    corsRequireOrigin = False,
    corsIgnoreFailures = False
}

app :: Application
app = cors (const $ Just corsPolicy) $ serve api server

