module Core.GroupGenerator where

import Types.DataTypes
import System.Random (newStdGen, randomRs)
import Data.List (sortOn)

-- Gera partidas de fase de grupos (turno único dentro de cada grupo)
gerarPartidasGrupos :: [Time] -> Int -> IO [[Partida]]
gerarPartidasGrupos times numGrupos = do
    gen <- newStdGen
    let n = length times
    let chaves = take n $ randomRs (0, 100000 :: Int) gen
    let timesEmbaralhados = map fst $ sortOn snd (zip times chaves)
    
    -- Distribuir times em grupos
    let grupos = distribuirEmGrupos timesEmbaralhados numGrupos
    
    -- Gerar partidas para cada grupo (turno único)
    return $ map gerarPartidasGrupo grupos

distribuirEmGrupos :: [Time] -> Int -> [[Time]]
distribuirEmGrupos times numGrupos =
    let
        n = length times
        timesPorGrupo = n `div` numGrupos
        timesExtras = n `mod` numGrupos
        -- Distribuir times extras nos primeiros grupos
        distribuirAux :: [Time] -> Int -> Int -> [[Time]]
        distribuirAux [] _ _ = []
        distribuirAux lista grupoAtual gruposRestantes
            | grupoAtual >= numGrupos = []
            | otherwise =
                let tamanhoGrupo = timesPorGrupo + (if grupoAtual < timesExtras then 1 else 0)
                    (grupo, resto) = splitAt tamanhoGrupo lista
                in grupo : distribuirAux resto (grupoAtual + 1) (gruposRestantes - 1)
    in
        distribuirAux times 0 numGrupos

gerarPartidasGrupo :: [Time] -> [Partida]
gerarPartidasGrupo times =
    [ criarPartida t1 t2
    | (i, t1) <- zip [0 :: Int ..] times
    , (j, t2) <- zip [0 :: Int ..] times
    , i < j
    ]

criarPartida :: Time -> Time -> Partida
criarPartida t1 t2 = Partida {
    mandante = t1,
    visitante = t2,
    dataPartida = Data 0 0 0,
    resultado = Nothing,
    local = cidade t1
}