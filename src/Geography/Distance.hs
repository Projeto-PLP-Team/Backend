module Geography.Distance where

import Data.Map (Map)
import qualified Data.Map as Map

type DistanceGraph = Map (String, String) Int

buildDistanceGraph :: [(String, String, Double, Double)] -> DistanceGraph
buildDistanceGraph cities = Map.fromList $ concatMap buildEdges cities
  where
    buildEdges (name1, _, lat1, lng1) = 
      map (\(name2, _, lat2, lng2) -> 
        ((name1, name2), haversineDistance lat1 lng1 lat2 lng2)
      ) cities

haversineDistance :: Double -> Double -> Double -> Double -> Int
haversineDistance lat1 lng1 lat2 lng2 =
    let
        r = 6371.0
        dLat = toRadians (lat2 - lat1)
        dLng = toRadians (lng2 - lng1)
        a = sin (dLat / 2) * sin (dLat / 2) +
            cos (toRadians lat1) * cos (toRadians lat2) *
            sin (dLng / 2) * sin (dLng / 2)
        c = 2 * atan2 (sqrt a) (sqrt (1 - a))
    in
        round (r * c)

toRadians :: Double -> Double
toRadians degrees = degrees * pi / 180.0

getDistance :: DistanceGraph -> String -> String -> Int
getDistance graph city1 city2
    | city1 == city2 = 0
    | otherwise = Map.findWithDefault 0 (city1, city2) graph

optimizeWithGraph :: DistanceGraph -> [(String, String)] -> [(String, String)]
optimizeWithGraph graph matches = optimizeMatches graph [] matches

optimizeMatches :: DistanceGraph -> [(String, String)] -> [(String, String)] -> [(String, String)]
optimizeMatches _ optimized [] = reverse optimized
optimizeMatches graph optimized remaining =
    let
        lastCity = case optimized of
            [] -> Nothing
            ((_, city):_) -> Just city
        scored = map (\m@(home, _) ->
                let score = case lastCity of
                        Nothing -> 0
                        Just lc -> getDistance graph lc home
                in (score, m)
            ) remaining
        (_, best) = minimum scored
        rest = filter (/= best) remaining
    in
        optimizeMatches graph (best : optimized) rest

-- Calcula a distância entre duas siglas de estados usando Haversine
obterDistancia :: String -> String -> Int
obterDistancia o d
    | o == d = 0
    | otherwise = 
        let c1 = getCoords o
            c2 = getCoords d
        in if c1 == (0,0) || c2 == (0,0) 
           then 800 -- Distancia de sigla desconhecida
           else round $ haversine c1 c2

-- | Coordenadas (Latitude, Longitude) das capitais de todos os estados brasileiros
getCoords :: String -> (Double, Double)
getCoords "AC" = (-9.97, -67.81)  -- Rio Branco
getCoords "AL" = (-9.66, -35.73)  -- Maceió
getCoords "AP" = (0.03, -51.06)   -- Macapá
getCoords "AM" = (-3.11, -60.02)  -- Manaus
getCoords "BA" = (-12.97, -38.50) -- Salvador
getCoords "CE" = (-3.71, -38.54)  -- Fortaleza
getCoords "DF" = (-15.79, -47.88) -- Brasília
getCoords "ES" = (-20.31, -40.31) -- Vitória
getCoords "GO" = (-16.68, -49.25) -- Goiânia
getCoords "MA" = (-2.53, -44.30)  -- São Luís
getCoords "MT" = (-15.60, -56.09) -- Cuiabá
getCoords "MS" = (-20.44, -54.61) -- Campo Grande
getCoords "MG" = (-19.91, -43.93) -- Belo Horizonte
getCoords "PA" = (-1.45, -48.50)  -- Belém
getCoords "PB" = (-7.11, -34.86)  -- João Pessoa
getCoords "PR" = (-25.42, -49.27) -- Curitiba
getCoords "PE" = (-8.05, -34.88)  -- Recife
getCoords "PI" = (-5.09, -42.80)  -- Teresina
getCoords "RJ" = (-22.90, -43.17) -- Rio de Janeiro
getCoords "RN" = (-5.79, -35.20)  -- Natal
getCoords "RS" = (-30.03, -51.21) -- Porto Alegre
getCoords "RO" = (-8.76, -63.90)  -- Porto Velho
getCoords "RR" = (2.82, -60.67)   -- Boa Vista
getCoords "SC" = (-27.59, -48.54) -- Florianópolis
getCoords "SP" = (-23.55, -46.63) -- São Paulo
getCoords "SE" = (-10.91, -37.07) -- Aracaju
getCoords "TO" = (-10.16, -48.33) -- Palmas
getCoords _    = (0.0, 0.0)

-- | Implementação da Fórmula de Haversine 
haversine :: (Double, Double) -> (Double, Double) -> Double
haversine (lat1, lon1) (lat2, lon2) =
    let r = 6371 -- Raio médio da Terra em KM
        dlat = toRad (lat2 - lat1)
        dlon = toRad (lon2 - lon1)
        a = sin (dlat/2)**2 + cos (toRad lat1) * cos (toRad lat2) * sin (dlon/2)**2
        c = 2 * atan2 (sqrt a) (sqrt (1-a))
    in r * c
  where
    toRad d = d * pi / 180

