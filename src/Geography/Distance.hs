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

