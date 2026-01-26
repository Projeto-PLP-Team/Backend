module API.Handlers where

import Database.Queries
import API.Types
import Types.DataTypes
import Core.MatchGenerator
import Core.RoundGenerator
import Core.DateGenerator
import Types.Restrictions
import Geography.Distance
import Data.UUID.V4 (nextRandom)
import Data.Text (Text, pack, unpack)
import Data.Maybe (fromMaybe)
import Data.List (find)
import Control.Monad.IO.Class (liftIO)
import Servant

generateMatchesHandler :: GenerateMatchesRequest -> Handler [MatchDTO]
generateMatchesHandler req = liftIO $ do
    conn <- getConnection
    teamsData <- getTeams conn
    
    let cityDTOs = cities req
    let distanceGraph = buildDistanceGraph $ map (\(CityDTO _ n s lat lng) ->
            (unpack n, unpack s,
             fromMaybe 0.0 lat, fromMaybe 0.0 lng)) cityDTOs
    
    let cityIds = map (\(CityDTO cid _ _ _ _) -> cid) cityDTOs
    let participatingTeams = filter (\(_, _, teamCityId, _, _) ->
            teamCityId `elem` cityIds) teamsData
    
    let haskellTeams = map (\(_, teamName, teamCityId, _, _) ->
            let cityName = case find (\(CityDTO cid _ _ _ _) -> teamCityId == cid) cityDTOs of
                    Just (CityDTO _ n _ _ _) -> unpack n
                    Nothing -> "Unknown"
            in Time (unpack teamName) cityName) participatingTeams
    
    estoque <- misturarEstoque $ gerarEstoque haskellTeams
    let turno = gerarTurnoCompleto restricoesPadrao (length haskellTeams) estoque
    
    let (startD, startM, startA) = startDate req
    let turnoAgendado = aplicarCalendario turno (Data startD startM startA) (intervalDays req)
    
    let matches = concat turnoAgendado
    let optimizedMatches = optimizeMatchesWithGraph distanceGraph matches
    
    matchIds <- sequence $ map (\_ -> fmap (pack . show) nextRandom) optimizedMatches
    
    let allMatches = zip matchIds optimizedMatches
    let (GenerateMatchesRequest reqCid _ _ _) = req
    let matchDTOs = map (\(mid, partida) ->
            let homeTeam = findTeamByName (nome (mandante partida)) teamsData
                awayTeam = findTeamByName (nome (visitante partida)) teamsData
            in MatchDTO mid reqCid
                (fromMaybe (pack "") homeTeam)
                (fromMaybe (pack "") awayTeam)
                (fmap fst (resultado partida))
                (fmap snd (resultado partida))
                (pack "pending")
                1
                Nothing
                (pack "league")
                1
                (Just (pack (local partida)))
            ) allMatches
    
    saveMatches conn $ map matchToTuple matchDTOs
    return matchDTOs

optimizeMatchesWithGraph :: DistanceGraph -> [Partida] -> [Partida]
optimizeMatchesWithGraph graph matches =
    let
        matchPairs = map (\p -> (cidade (mandante p), cidade (visitante p))) matches
        optimizedPairs = optimizeWithGraph graph matchPairs
        optimizedMatches = map (\(homeCity, awayCity) ->
            fromMaybe (head matches) $ find (\p -> 
                cidade (mandante p) == homeCity && cidade (visitante p) == awayCity) matches) optimizedPairs
    in
        optimizedMatches

findTeamByName :: String -> [(Text, Text, Text, Text, Text)] -> Maybe Text
findTeamByName teamName teams = fmap (\(tid, _, _, _, _) -> tid) $ 
    find (\(_, tn, _, _, _) -> unpack tn == teamName) teams

matchToTuple :: MatchDTO -> (Text, Text, Text, Text, Maybe Int, Maybe Int, Text, Int, Maybe Text, Text, Int, Maybe Text)
matchToTuple (MatchDTO mid cid htid atid hsc asc st rnd grp ph mn vn) = 
    (mid, cid, htid, atid, hsc, asc, st, rnd, grp, ph, mn, vn)

