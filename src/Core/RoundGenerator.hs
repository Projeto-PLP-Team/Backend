module Core.RoundGenerator where

import Types.DataTypes
import Types.Restrictions (Restricoes)
import Validation.RoundValidator (validarRodada)

gerarRodada :: Restricoes -> Historico -> Int -> Rodada -> Estoque -> (Rodada, Estoque)
gerarRodada _ _ 0 escolhidos estoque = (escolhidos, estoque)
gerarRodada _ _ _ escolhidos [] = (escolhidos, [])
gerarRodada config historico meta escolhidos (p:ps) =
    if validarRodada config historico (p : escolhidos)
    then gerarRodada config historico (meta - 1) (p : escolhidos) ps
    else let (rodadaEscolhida, sobra) = gerarRodada config historico meta escolhidos ps
        in (rodadaEscolhida, p : sobra)

gerarTurnoCompleto :: Restricoes -> Int -> Estoque -> Turno
gerarTurnoCompleto _ _ [] = []
gerarTurnoCompleto config qtdTimes estoque =
    gerarTurnoComHistorico config qtdTimes [] estoque

gerarTurnoComHistorico :: Restricoes -> Int -> Historico -> Estoque -> Turno
gerarTurnoComHistorico _ _ _ [] = []
gerarTurnoComHistorico config qtdTimes historico estoque =
    let
        meta = qtdTimes `div` 2
        (rodadaAtual, sobraEstoque) = gerarRodada config historico meta [] estoque
    in
        rodadaAtual : gerarTurnoComHistorico config qtdTimes (rodadaAtual : historico) sobraEstoque

