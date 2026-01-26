module Main where

import Network.Wai.Handler.Warp (run)
import API.Server (app)
import Database.Schema (initializeDatabase)

main :: IO ()
main = do
    initializeDatabase
    putStrLn "Servidor iniciando na porta 8080..."
    run 8080 app

