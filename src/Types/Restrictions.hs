module Types.Restrictions where

data Restricoes = Restricoes {
    restricaoGeografica :: Bool,
    restricaoConflito :: Bool,
    maxSequencia :: Int
} deriving (Show)

restricoesPadrao :: Restricoes
restricoesPadrao = Restricoes {
    restricaoGeografica = False,
    restricaoConflito = True,
    maxSequencia = 1
}

