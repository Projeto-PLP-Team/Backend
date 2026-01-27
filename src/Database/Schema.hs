module Database.Schema (initializeDatabase) where

import Database.Storage (saveCity)
import Data.Text (pack)
import Data.UUID.V4 (nextRandom)

-- Todas as capitais do Brasil
capitaisBrasil :: [(String, String, Double, Double)]
capitaisBrasil = [
    ("Rio Branco", "AC", -9.97, -67.81),
    ("Maceió", "AL", -9.66, -35.73),
    ("Macapá", "AP", 0.03, -51.06),
    ("Manaus", "AM", -3.11, -60.02),
    ("Salvador", "BA", -12.97, -38.50),
    ("Fortaleza", "CE", -3.71, -38.54),
    ("Brasília", "DF", -15.79, -47.88),
    ("Vitória", "ES", -20.31, -40.31),
    ("Goiânia", "GO", -16.68, -49.25),
    ("São Luís", "MA", -2.53, -44.30),
    ("Cuiabá", "MT", -15.60, -56.09),
    ("Campo Grande", "MS", -20.44, -54.61),
    ("Belo Horizonte", "MG", -19.91, -43.93),
    ("Belém", "PA", -1.45, -48.50),
    ("João Pessoa", "PB", -7.11, -34.86),
    ("Curitiba", "PR", -25.42, -49.27),
    ("Recife", "PE", -8.05, -34.88),
    ("Teresina", "PI", -5.09, -42.80),
    ("Rio de Janeiro", "RJ", -22.90, -43.17),
    ("Natal", "RN", -5.79, -35.20),
    ("Porto Alegre", "RS", -30.03, -51.21),
    ("Porto Velho", "RO", -8.76, -63.90),
    ("Boa Vista", "RR", 2.82, -60.67),
    ("Florianópolis", "SC", -27.59, -48.54),
    ("São Paulo", "SP", -23.55, -46.63),
    ("Aracaju", "SE", -10.91, -37.07),
    ("Palmas", "TO", -10.16, -48.33)
    ]

initializeDatabase :: IO ()
initializeDatabase = do
    -- Adicionar todas as capitais
    mapM_ (\(nome, estado, lat, lng) -> do
        cityId <- fmap (pack . show) nextRandom
        saveCity cityId (pack nome) (pack estado) (Just lat) (Just lng)
        ) capitaisBrasil
    
