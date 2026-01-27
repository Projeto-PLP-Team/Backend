module Database.Queries where

import Database.Storage
import Data.Text (Text)

getConnection :: IO ()
getConnection = return ()

saveCity :: () -> Text -> Text -> Text -> Maybe Double -> Maybe Double -> IO ()
saveCity _ cityId name state lat lng = Database.Storage.saveCity cityId name state lat lng

getCities :: () -> IO [(Text, Text, Text, Maybe Double, Maybe Double)]
getCities _ = Database.Storage.getCities

saveTeam :: () -> Text -> Text -> Text -> Text -> Text -> IO ()
saveTeam _ teamId name cityId primaryColor secondaryColor = Database.Storage.saveTeam teamId name cityId primaryColor secondaryColor

getTeams :: () -> IO [(Text, Text, Text, Text, Text)]
getTeams _ = Database.Storage.getTeams

saveChampionship :: () -> Text -> Text -> Text -> Text -> Text -> Maybe Int -> IO ()
saveChampionship _ champId name sport format status numGroups = Database.Storage.saveChampionship champId name sport format status numGroups

saveChampionshipTeams :: () -> Text -> [Text] -> IO ()
saveChampionshipTeams _ champId teamIds = Database.Storage.saveChampionshipTeams champId teamIds

saveMatches :: () -> [(Text, Text, Text, Text, Maybe Int, Maybe Int, Text, Int, Maybe Text, Text, Int, Maybe Text)] -> IO ()
saveMatches _ matches = do
    case matches of
        [] -> return ()
        (_, champId, _, _, _, _, _, _, _, _, _, _):_ -> 
            Database.Storage.saveMatches champId matches

getMatches :: () -> Text -> IO [(Text, Text, Text, Maybe Int, Maybe Int, Text, Int, Maybe Text, Text, Int, Maybe Text)]
getMatches _ champId = Database.Storage.getMatches champId

deleteCity :: () -> Text -> IO ()
deleteCity _ cityId = Database.Storage.deleteCity cityId

deleteTeam :: () -> Text -> IO ()
deleteTeam _ teamId = Database.Storage.deleteTeam teamId

updateMatch :: () -> Text -> Text -> Maybe Int -> Maybe Int -> Text -> IO ()
updateMatch _ champId matchId homeScore awayScore status = Database.Storage.updateMatch champId matchId homeScore awayScore status

getChampionship :: () -> Text -> IO (Maybe (Text, Text, Text, Text, Text, Maybe Int))
getChampionship _ champId = Database.Storage.getChampionship champId

getMatchByChampionshipAndId :: () -> Text -> Text -> IO (Maybe (Text, Text, Text, Maybe Int, Maybe Int, Text, Int, Maybe Text, Text, Int, Maybe Text))
getMatchByChampionshipAndId _ champId matchId = Database.Storage.getMatchByChampionshipAndId champId matchId

getChampionshipTeams :: () -> Text -> IO [Text]
getChampionshipTeams _ champId = Database.Storage.getChampionshipTeams champId
