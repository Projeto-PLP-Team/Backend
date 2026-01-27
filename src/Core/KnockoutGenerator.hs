module Core.KnockoutGenerator where

import Types.DataTypes
import System.Random (newStdGen, randomRs)
import Data.List (sortOn)

-- Gera partidas de mata-mata (sorteio aleatório)
-- Garante que todos os times joguem na primeira rodada
gerarPartidasMataMata :: [Time] -> IO [Partida]
gerarPartidasMataMata times = do
    gen <- newStdGen
    let n = length times
    let chaves = take n $ randomRs (0, 100000 :: Int) gen
    let timesEmbaralhados = map fst $ sortOn snd (zip times chaves)
    
    -- Garantir que todos os times joguem na primeira rodada
    if n `mod` 2 == 0
        then do
            -- Número par: todos jogam normalmente
            return $ gerarRodadaMataMata timesEmbaralhados 1
        else do
            -- Número ímpar: fazer o último time jogar contra o primeiro
            -- Isso garante que todos joguem pelo menos uma vez
            case timesEmbaralhados of
                [] -> return []
                [_] -> return []  -- Apenas um time, não há partida
                ts -> do
                    let (timesParaRodada, resto) = splitAt (n - 1) ts
                    case resto of
                        [timeComBye] -> do
                            -- Fazer o time com bye jogar contra o primeiro time
                            let partidasNormais = gerarRodadaMataMata timesParaRodada 1
                            let partidaBye = criarPartida timeComBye (head timesParaRodada)
                            return $ partidaBye : partidasNormais
                        _ -> return $ gerarRodadaMataMata ts 1

calcularBracketSize :: Int -> Int
calcularBracketSize n
    | n <= 2 = 2
    | n <= 4 = 4
    | n <= 8 = 8
    | n <= 16 = 16
    | n <= 32 = 32
    | otherwise = 64

gerarRodadaMataMata :: [Time] -> Int -> [Partida]
gerarRodadaMataMata [] _ = []
gerarRodadaMataMata [_] _ = []
gerarRodadaMataMata times _ =
    let
        metade = length times `div` 2
        pares = zip (take metade times) (drop metade times)
        partidas = filter (\p -> nome (mandante p) /= "BYE" && nome (visitante p) /= "BYE") $
            map (\(t1, t2) -> criarPartida t1 t2) pares
    in
        partidas

criarPartida :: Time -> Time -> Partida
criarPartida t1 t2 = Partida {
    mandante = t1,
    visitante = t2,
    dataPartida = Data 0 0 0,
    resultado = Nothing,
    local = cidade t1
}