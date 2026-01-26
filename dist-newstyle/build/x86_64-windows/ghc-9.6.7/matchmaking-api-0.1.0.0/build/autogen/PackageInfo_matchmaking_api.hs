{-# LANGUAGE NoRebindableSyntax #-}
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module PackageInfo_matchmaking_api (
    name,
    version,
    synopsis,
    copyright,
    homepage,
  ) where

import Data.Version (Version(..))
import Prelude

name :: String
name = "matchmaking_api"
version :: Version
version = Version [0,1,0,0] []

synopsis :: String
synopsis = "API de Matchmaking para Campeonatos"
copyright :: String
copyright = ""
homepage :: String
homepage = ""
