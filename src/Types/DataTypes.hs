module Types.DataTypes where

data Time = Time {
    nome :: String,
    cidade :: String
} deriving (Eq, Read)

data Local = Casa | Fora deriving (Eq, Show)

data Partida = Partida {
    mandante :: Time,
    visitante :: Time,
    dataPartida :: Data,
    resultado :: Maybe (Int, Int),
    local :: String
} deriving (Eq, Read)

data Data = Data {
    dia :: Int,
    mes :: Int,
    ano :: Int
} deriving (Eq, Ord, Read)

type Rodada = [Partida]
type Estoque = [Partida]
type Historico = [Rodada]
type Turno = [Rodada]

type Resultado = (Int, Int)

data LinhaTabela = LinhaTabela {
    tTime   :: Time,
    pontos  :: Int,
    jogos   :: Int,
    vitorias :: Int,
    golsPro :: Int,
    golsContra :: Int
} deriving (Show, Eq)

instance Show Data where
    show (Data d m a) =
        if d == 0 && m == 0 && a == 0
        then "Data a definir"
        else show d ++ "/" ++ show m ++ "/" ++ show a

instance Show Time where
    show t = nome t

instance Show Partida where
    show p =
        let
            versus = nome (mandante p) ++ " x " ++ nome (visitante p)
            localJogo = " (" ++ local p ++ ")"
            dataStr = case dataPartida p of
                Data 0 0 0 -> " [Data a definir]"
                d          -> " [" ++ show d ++ "]"
            placar = case resultado p of
                Nothing -> ""
                Just (gA, gB) -> " (" ++ show gA ++ "x" ++ show gB ++ ")"
        in
            versus ++ placar ++ localJogo ++ dataStr

