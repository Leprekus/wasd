{-# LANGUAGE NoRebindableSyntax #-}
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module PackageInfo_wasd (
    name,
    version,
    synopsis,
    copyright,
    homepage,
  ) where

import Data.Version (Version(..))
import Prelude

name :: String
name = "wasd"
version :: Version
version = Version [0,1,0,0] []

synopsis :: String
synopsis = "Code editor"
copyright :: String
copyright = ""
homepage :: String
homepage = ""
