module API.Handlers where

import Database.Queries
import API.Types
import Types.DataTypes
import Core.MatchGenerator
import Core.RoundGenerator
import Core.DateGenerator
import Core.KnockoutGenerator
import Core.GroupGenerator
import Types.Restrictions
import Geography.Distance
import Data.UUID.V4 (nextRandom)
import Data.Text (Text, pack, unpack)
import Data.Maybe (fromMaybe)
import Data.List (find)
import qualified Data.Map as Map
import Control.Monad.IO.Class (liftIO)
import Servant
import Prelude hiding (sqrt)
import qualified Prelude as P

generateMatchesHandler :: GenerateMatchesRequest -> Handler [MatchDTO]
generateMatchesHandler (GenerateMatchesRequest reqChampId startDt intervalDaysVal cityDTOs roundTypeVal) = liftIO $ do
    conn <- getConnection
    teamsData <- getTeams conn
    
    -- Buscar formato do campeonato
    champData <- getChampionship conn reqChampId
    let formatStr = case champData of
            Just (_, _, _, fmt, _, _) -> unpack fmt
            Nothing -> "league"  -- Default
    
    -- Buscar times selecionados para o campeonato
    selectedTeamIds <- getChampionshipTeams conn reqChampId
    
    -- Filtrar apenas os times selecionados para o campeonato
    let participatingTeams = filter (\(tid, _, _, _, _) ->
            tid `elem` selectedTeamIds) teamsData
    
    if null participatingTeams
        then return []  -- Se não há times selecionados, retornar lista vazia
        else do
            let distanceGraph = buildDistanceGraph $ map (\(CityDTO _ n s lat lng) ->
                    (unpack n, unpack s,
                     fromMaybe 0.0 lat, fromMaybe 0.0 lng)) cityDTOs
            
            -- Converter para tipos Haskell, mantendo a ordem dos times selecionados
            let haskellTeams = map (\(_, teamName, teamCityId, _, _) ->
                    let cityName = case find (\(CityDTO cid _ _ _ _) -> teamCityId == cid) cityDTOs of
                            Just (CityDTO _ n _ _ _) -> unpack n
                            Nothing -> "Unknown"
                    in Time (unpack teamName) cityName) participatingTeams
            
            let (startD, startM, startA) = startDt
            -- roundType: "single" = turno único, "double" = turno e returno
            let roundTypeValFinal = case roundTypeVal of
                    Just rt -> unpack rt
                    Nothing -> "single"  -- Default: turno único
            
            -- Gerar partidas baseado no formato
            allPartidas <- case formatStr of
                "knockout" -> do
                    partidas <- gerarPartidasMataMata haskellTeams
                    let numTimes = length haskellTeams
                    -- Determinar fase baseado no número de times
                    let fase = case numTimes of
                            n | n <= 2 -> "final"
                            n | n <= 4 -> "semi_final"
                            n | n <= 8 -> "quarter_final"
                            n | n <= 16 -> "round_of_16"
                            _ -> "round_of_16"
                    return $ zipWith (\p idx -> (p, 1, Nothing, fase, idx)) partidas [1..]
                "groups" -> do
                    numGroups <- case champData of
                        Just (_, _, _, _, _, Just ng) -> return ng
                        _ -> return 4  -- Default 4 grupos
                    gruposPartidas <- gerarPartidasGrupos haskellTeams numGroups
                    let groupLetters = ['A'..'Z']
                    -- Distribuir partidas de cada grupo em rodadas
                    let allGroupMatches = concat $ zipWith (\gLetter grupo ->
                            let numPartidas = length grupo
                                -- Calcular número de rodadas (aproximadamente sqrt do número de partidas)
                                numRodadas = max 1 (ceiling (P.sqrt (fromIntegral numPartidas :: Double)))
                                partidasPorRodada = if numRodadas > 0 then (numPartidas + numRodadas - 1) `div` numRodadas else numPartidas
                                partidasComRodada = zipWith (\p idx -> 
                                    let rodada = if partidasPorRodada > 0 then (idx - 1) `div` partidasPorRodada + 1 else 1
                                    in (p, rodada, Just gLetter, "group", idx)
                                    ) grupo [1..]
                            in partidasComRodada
                            ) (take (length gruposPartidas) groupLetters) gruposPartidas
                    return allGroupMatches
                _ -> do  -- league (pontos corridos)
                    -- Gera estoque: cada time joga contra cada outro apenas uma vez
                    -- Exemplo: Time A vs Time B (Time A em casa)
                    estoque <- misturarEstoque $ gerarEstoque haskellTeams
                    let turno = gerarTurnoCompleto restricoesPadrao (length haskellTeams) estoque
                    let turnoAgendado = aplicarCalendario turno (Data startD startM startA) intervalDaysVal
                    let numRodadas = length turnoAgendado
                    
                    -- Criar lista de partidas com suas rodadas originais
                    let matchesComRodada = concat $ zipWith (\rodada partidas -> 
                            map (\p -> (p, rodada)) partidas) [1::Int ..] turnoAgendado
                    
                    -- Criar mapa de rodadas baseado nos times (mandante, visitante)
                    let rodadaMap = Map.fromList $ map (\(p, rnd) -> 
                            ((nome (mandante p), nome (visitante p)), rnd)) matchesComRodada
                    
                    -- Otimizar ordem das partidas mantendo informação da rodada
                    let matches = map fst matchesComRodada
                    let optimizedMatches = optimizeMatchesWithGraph distanceGraph matches
                    -- Reconstruir lista mantendo rodadas originais usando o mapa
                    let optimizedComRodada = map (\p -> 
                            let key = (nome (mandante p), nome (visitante p))
                            in (p, Map.findWithDefault 1 key rodadaMap)) optimizedMatches
                    
                    -- Se for turno e returno ("double"), adicionar partidas de volta
                    -- Garante que cada time joga 2 vezes contra cada adversário:
                    -- 1. Uma vez em casa (turno)
                    -- 2. Uma vez fora (returno - inverte mando)
                    let allMatchesComRodada = if roundTypeValFinal == "double"
                            then optimizedComRodada ++ map (\(p, rnd) -> (
                                Partida {
                                    mandante = visitante p,  -- Time que era visitante agora é mandante
                                    visitante = mandante p,  -- Time que era mandante agora é visitante
                                    dataPartida = dataPartida p,
                                    resultado = Nothing,
                                    local = cidade (visitante p)  -- Local é a cidade do novo mandante
                                }, rnd + numRodadas)) optimizedComRodada
                            else optimizedComRodada
                    
                    return $ zipWith (\(p, rnd) idx -> (p, rnd, Nothing, "league", idx)) allMatchesComRodada [1::Int ..]
            
            -- Converter para MatchDTOs
            matchIds <- sequence $ map (\_ -> fmap (pack . show) nextRandom) allPartidas
            let matchDTOs = zipWith (\(partida, rnd, grp, phaseStr, matchNum) mid ->
                    let homeTeam = findTeamByName (nome (mandante partida)) teamsData
                        awayTeam = findTeamByName (nome (visitante partida)) teamsData
                        groupText = fmap (\g -> pack [g]) grp
                    in MatchDTO mid reqChampId
                        (fromMaybe (pack "") homeTeam)
                        (fromMaybe (pack "") awayTeam)
                        (fmap fst (resultado partida))
                        (fmap snd (resultado partida))
                        (pack "pending")
                        rnd
                        groupText
                        (pack phaseStr)
                        matchNum
                        (Just (pack (local partida)))
                    ) allPartidas matchIds
            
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

