module Core.Simulator (gerarClassificacao) where

import Types.DataTypes
import Data.List (sortOn)
import Data.Ord (Down(..))

gerarClassificacao :: [Time] -> Turno -> [LinhaTabela]
gerarClassificacao times turno =
    let
        todasAsPartidas = concat turno
        partidasComResultado = filter (\p -> case resultado p of
                                                Just _ -> True
                                                Nothing -> False) todasAsPartidas
        tabelaInicial = map (\t -> LinhaTabela t 0 0 0 0 0) times
        tabelaFinal = foldl processarPartida tabelaInicial partidasComResultado
    in
        sortOn (\l -> (Down (pontos l), Down (vitorias l), Down (golsPro l - golsContra l))) tabelaFinal

processarPartida :: [LinhaTabela] -> Partida -> [LinhaTabela]
processarPartida tabela partida =
    case resultado partida of
        Nothing -> tabela
        Just (gMandante, gVisitante) ->
            map (atualizarStats partida gMandante gVisitante) tabela

atualizarStats :: Partida -> Int -> Int -> LinhaTabela -> LinhaTabela
atualizarStats p gM gV linha
    | nome (tTime linha) == nome (mandante p) = atualizarLinha linha gM gV
    | nome (tTime linha) == nome (visitante p) = atualizarLinha linha gV gM
    | otherwise = linha

atualizarLinha :: LinhaTabela -> Int -> Int -> LinhaTabela
atualizarLinha l gp gc = l {
    jogos = jogos l + 1,
    golsPro = golsPro l + gp,
    golsContra = golsContra l + gc,
    pontos = pontos l + (if gp > gc then 3 else if gp == gc then 1 else 0),
    vitorias = vitorias l + (if gp > gc then 1 else 0)
}

