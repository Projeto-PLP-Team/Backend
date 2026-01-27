module Core.MatchGenerator where

import Types.DataTypes
import System.Random (newStdGen, randomRs)
import Data.List (sortOn)

-- Gera estoque de partidas (cada time joga contra cada outro apenas uma vez)
gerarEstoque :: [Time] -> [Partida]
gerarEstoque times =
    [ criarPartida m v
    | (i, m) <- zip [0::Int ..] times
    , (j, v) <- zip [0::Int ..] times
    , i < j ]

criarPartida :: Time -> Time -> Partida
criarPartida t1 t2 = Partida {
    mandante = t1,
    visitante = t2,
    dataPartida = Data 0 0 0,
    resultado = Nothing,
    local = cidade t1
}

misturarEstoque :: Estoque -> IO Estoque
misturarEstoque estoque = do
    gen <- newStdGen
    let n = length estoque
    let chaves = take n $ randomRs (0, 100000 :: Int) gen
    return $ map fst $ sortOn snd (zip estoque chaves)

