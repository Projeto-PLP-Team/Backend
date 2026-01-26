module Core.DateGenerator (aplicarCalendario, avancarDias) where

import Types.DataTypes

aplicarCalendario :: Turno -> Data -> Int -> Turno
aplicarCalendario [] _ _ = []
aplicarCalendario (rodada:proximasRodadas) dataAtual intervalo =
    let
        rodadaAgendada = map (\jogo -> jogo { dataPartida = dataAtual }) rodada
        proximaData = avancarDias intervalo dataAtual
    in
        rodadaAgendada : aplicarCalendario proximasRodadas proximaData intervalo

avancarUmDia :: Data -> Data
avancarUmDia (Data d m a)
    | d < 30 = Data (d + 1) m a
    | m < 12 = Data 1 (m + 1) a
    | otherwise = Data 1 1 (a + 1)

avancarDias :: Int -> Data -> Data
avancarDias n dataAtual
    | n <= 0 = dataAtual
    | otherwise = avancarDias (n - 1) (avancarUmDia dataAtual)

