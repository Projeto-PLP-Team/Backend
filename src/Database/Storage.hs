module Database.Storage where

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import Control.Concurrent.MVar
import System.IO.Unsafe

type Storage = MVar (Map Text [Text])

citiesStorage :: MVar (Map Text (Text, Text, Text, Maybe Double, Maybe Double))
citiesStorage = unsafePerformIO $ newMVar Map.empty

teamsStorage :: MVar (Map Text (Text, Text, Text, Text, Text))
teamsStorage = unsafePerformIO $ newMVar Map.empty

championshipsStorage :: MVar (Map Text (Text, Text, Text, Text, Text, Maybe Int))
championshipsStorage = unsafePerformIO $ newMVar Map.empty

championshipTeamsStorage :: MVar (Map Text [Text])
championshipTeamsStorage = unsafePerformIO $ newMVar Map.empty

matchesStorage :: MVar (Map Text [(Text, Text, Text, Maybe Int, Maybe Int, Text, Int, Maybe Text, Text, Int, Maybe Text)])
matchesStorage = unsafePerformIO $ newMVar Map.empty

saveCity :: Text -> Text -> Text -> Maybe Double -> Maybe Double -> IO ()
saveCity cityId name state lat lng = do
    modifyMVar_ citiesStorage $ \m -> return $ Map.insert cityId (cityId, name, state, lat, lng) m

getCities :: IO [(Text, Text, Text, Maybe Double, Maybe Double)]
getCities = do
    m <- readMVar citiesStorage
    return $ Map.elems m

saveTeam :: Text -> Text -> Text -> Text -> Text -> IO ()
saveTeam teamId name cityId primaryColor secondaryColor = do
    modifyMVar_ teamsStorage $ \m -> return $ Map.insert teamId (teamId, name, cityId, primaryColor, secondaryColor) m

getTeams :: IO [(Text, Text, Text, Text, Text)]
getTeams = do
    m <- readMVar teamsStorage
    return $ Map.elems m

saveChampionship :: Text -> Text -> Text -> Text -> Text -> Maybe Int -> IO ()
saveChampionship champId name sport format status numGroups = do
    modifyMVar_ championshipsStorage $ \m -> return $ Map.insert champId (champId, name, sport, format, status, numGroups) m

saveChampionshipTeams :: Text -> [Text] -> IO ()
saveChampionshipTeams champId teamIds = do
    modifyMVar_ championshipTeamsStorage $ \m -> return $ Map.insert champId teamIds m

saveMatches :: Text -> [(Text, Text, Text, Text, Maybe Int, Maybe Int, Text, Int, Maybe Text, Text, Int, Maybe Text)] -> IO ()
saveMatches champId matches = do
    let matchData = map (\(matchId, _, home, away, hs, as, st, rn, gn, ph, mn, vn) ->
            (matchId, home, away, hs, as, st, rn, gn, ph, mn, vn)) matches
    modifyMVar_ matchesStorage $ \m ->
        let existing = Map.findWithDefault [] champId m
        in return $ Map.insert champId (existing ++ matchData) m

getMatches :: Text -> IO [(Text, Text, Text, Maybe Int, Maybe Int, Text, Int, Maybe Text, Text, Int, Maybe Text)]
getMatches champId = do
    m <- readMVar matchesStorage
    return $ Map.findWithDefault [] champId m

initializeDatabase :: IO ()
initializeDatabase = do
    putStrLn "Banco de dados em memória inicializado"
