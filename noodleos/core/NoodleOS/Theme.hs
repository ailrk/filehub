{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ViewPatterns #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- This module defines and implements theme related types and logic.
module NoodleOS.Theme
  ( Theme(..)
  , CustomTheme(..)
  , customTheme2Css
  , parse
  ) where

import NoodleOS.Prelude
import Text.ParserCombinators.ReadP
import Data.Char (isAlphaNum, isSpace)
import Data.String.Interpolate (iii)
import Text.Debug (Debug (..))


-- An example theme file
--  :root {
--      --frontground: #DCD7BA;
--      --background1: #2d2d2d;
--      --background2: #262626;
--      --background3: #3b3b3b;
--      --primary: #E6C384;
--      --secondary: #E46876;
--      --tertiary: #FFA066;
--  }
--
-- All theme files should have the same format.


data Theme = Dark | Light deriving (Eq)


instance Debug Theme where debug = show


instance Show Theme where
  show = \case
    Dark  -> "dark"
    Light -> "light"


instance Read Theme where
  readsPrec _ s = do
    let theme =
          case s of
          "dark"  -> Dark
          "light" -> Light
          _       -> Dark
    pure (theme, "")


data CustomTheme = CustomTheme
  { frontground :: Text
  , background1 :: Text
  , background2 :: Text
  , background3 :: Text
  , primary     :: Text
  , secondary   :: Text
  , tertiary    :: Text
  , dark        :: Text
  , light       :: Text
  }
  deriving (Eq, Show)


instance Debug CustomTheme where debug = show


-- | A custom theme as CSS, standing in for the built-in light or dark one
-- (the page's root says which is shown: see js/theme.ts).
customTheme2Css :: Theme -> CustomTheme -> ByteString
customTheme2Css theme CustomTheme
  { frontground, background1, background2, background3, primary, secondary, tertiary, dark, light } =
  [iii|
    :root[data-theme="#{show theme}"] {
        color-scheme: #{show theme};
        --frontground: #{frontground};
        --background1: #{background1};
        --background2: #{background2};
        --background3: #{background3};
        --primary:     #{primary};
        --secondary:   #{secondary};
        --tertiary:    #{tertiary};
        --dark:        #{dark};
        --light:       #{light};
    }
  |]


-- Parse CSS variable definition
cssVar :: ReadP (String, String)
cssVar = do
  skipSpaces
  name <- munch1 (\c -> isAlphaNum c || c == '-')
  skipSpaces
  _ <- char ':'
  skipSpaces
  val <- munch1 (\c -> not (isSpace c) && c /= ';')
  _ <- char ';'
  skipSpaces
  return (name, val)


-- Parse multiple definitions in a :root block
cssVars :: ReadP [(String, String)]
cssVars = between (string ":root" >> skipSpaces >> char '{') (char '}') (many cssVar)


-- Extract background1 value from full text
parse :: String -> ByteString -> Maybe String
parse color txt =
  case readP_to_S cssVars (bs_unpackChars txt) of
    []      -> Nothing
    results -> lookup color (fst (last results))
