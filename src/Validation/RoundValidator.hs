module Validation.RoundValidator where

import Types.DataTypes
import Types.Restrictions
import Data.List (nub)

validarRodada :: Restricoes -> Historico -> Rodada -> Bool
validarRodada config historico partidas =
    not (timesRepetidos partidas) &&
    checarConflito config partidas &&
    checarSequencia config historico partidas

timesRepetidos :: [Partida] -> Bool
timesRepetidos [] = False
timesRepetidos (p:ps) =
    timeNoJogo (mandante p) ps ||
    timeNoJogo (visitante p) ps ||
    timesRepetidos ps
    where
        timeNoJogo t lista = any (\j -> t == mandante j || t == visitante j) lista

checarConflito :: Restricoes -> Rodada -> Bool
checarConflito config partidas
    | not (restricaoConflito config) = True
    | otherwise =
        let
            mandantes = map mandante partidas
            cidades = map cidade mandantes
            qtdcidades = nub cidades
        in
            length cidades == length qtdcidades

checarSequencia :: Restricoes -> Historico -> Rodada -> Bool
checarSequencia config historico partidas
    | null historico = True
    | maxSequencia config <= 0 = True
    | otherwise = all (verificarLimite config historico) partidas

verificarLimite :: Restricoes -> Historico -> Partida -> Bool
verificarLimite config historico p =
    let
        timeMandante = mandante p
        timeVisitante = visitante p
        limite = maxSequencia config
        sequenciaMandante = 1 + contarSequencia timeMandante Casa historico
        sequenciaVisitante = 1 + contarSequencia timeVisitante Fora historico
    in
        sequenciaMandante <= limite && sequenciaVisitante <= limite

contarSequencia :: Time -> Local -> Historico -> Int
contarSequencia _ _ [] = 0
contarSequencia timeAtual localAtual (r:rs)
    | jogouNesseLocal timeAtual localAtual r = 1 + contarSequencia timeAtual localAtual rs
    | otherwise = 0

jogouNesseLocal :: Time -> Local -> Rodada -> Bool
jogouNesseLocal timeAtual Casa rodadaAtual = any (\p -> nome (mandante p) == nome timeAtual) rodadaAtual
jogouNesseLocal timeAtual Fora rodadaAtual = any (\p -> nome (visitante p) == nome timeAtual) rodadaAtual

