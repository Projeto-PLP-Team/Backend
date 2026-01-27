module Validation.RoundValidator where

import Types.DataTypes
import Types.Restrictions
import Geography.Distance (obterDistancia)
import Data.List (nub)

validarRodada :: Restricoes -> Historico -> Rodada -> Bool
validarRodada config historico partidas =
    not (timesRepetidos partidas) &&
    checarConflito config partidas &&
    checarSequencia config historico partidas &&
    checarGeografia config historico partidas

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

-- LOGICA DE GEOGRAFIA E CANSAÇO ACUMULADO
checarGeografia :: Restricoes -> Historico -> Rodada -> Bool
checarGeografia config historico partidas
    | not (restricaoGeografica config) = True
    | null historico = True -- Primeira rodada não tem acúmulo
    | otherwise = all (validarFadigaTime historico) partidas

validarFadigaTime :: Historico -> Partida -> Bool
validarFadigaTime hist partida =
    let 
        tVisitante = visitante partida
        -- Distância da viagem atual
        distAtual = obterDistancia (cidade $ mandante partida) (cidade tVisitante)
        -- Distância percorrida na rodada anterior
        distAnterior = buscarDistanciaAnterior tVisitante (head hist)
        
        limiteKmAcumulado = 2500 -- Máximo de KM em duas rodadas seguidas
    in 
        (distAtual + distAnterior) <= limiteKmAcumulado

buscarDistanciaAnterior :: Time -> Rodada -> Int
buscarDistanciaAnterior t rodada =
    -- Filtra se o time foi visitante na rodada passada
    case filter (\p -> nome (visitante p) == nome t) rodada of
        [p] -> obterDistancia (cidade $ mandante p) (cidade $ visitante p)
        _   -> 0 -- Se jogou em casa, a distância de viagem foi zero

