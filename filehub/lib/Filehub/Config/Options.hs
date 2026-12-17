-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- This module implements the command line option parser. Config generated from
-- the option parser will be combined with Config generated from the config file
-- to create the final `Config`.
module Filehub.Config.Options (parseOptions , Options(..)) where

import Filehub.Prelude
import Filehub.Config
import Filehub.Auth.Types qualified as Auth.Simple
import Options.Applicative
  ( Parser
  , ReadM
  , Alternative (..)
  , option
  , str
  , long
  , metavar
  , help
  , eitherReader
  , switch
  , auto
  , value
  , flag'
  , short
  , execParser
  , info, (<**>)
  , helper
  , fullDesc
  , progDesc
  , optional
  )
import Filehub.Theme (Theme (..))
import Data.List.Split (splitOn)
import Filehub.Locale (Locale (..))
import Filehub.Backend (Backend(..), Field(..), SomeBackend(..), backends)
import Text.Toml (TomlValue(..))
import Log (LogLevel (..))


data Options = Options
  { optionConfig      :: Config Maybe
  , configFiles       :: [FilePath]
  -- ^ Paths of toml configuration files (merged in order, last wins for scalars).
  , statePath         :: Maybe FilePath
  -- ^ The state file (SQLite): what Settings changes, sessions, share links...
  }


-- | A target from a flag, one per backend (--fs ROOT, --s3 BUCKET): the same
-- as a [[target]] table with the one setting Settings also asks for.
targetConfig :: Parser TargetConfig
targetConfig = asum [ flagTarget b f | SomeBackend b <- backends, f : _ <- [b.fields] ]
  where
    flagTarget b f =
      (\v -> TargetConfig { backend = b.name, settings = map_singleton f.key (TString v) })
        <$> option str (mconcat
              [ long (txt_unpack b.name)
              , metavar (txt_unpack (txt_toUpper f.key))
              , help (txt_unpack (b.label <> " target"))
              ])


simpleAuthUserRecords :: Parser SimpleAuthUserRecords
simpleAuthUserRecords = SimpleAuthUserRecords <$> (pure [] <|> some loginUserConfig)


loginUserConfig :: Parser Auth.Simple.UserRecord
loginUserConfig =
  option parseUserRecord
      $ mconcat
      $ [ long "login"
        , metavar "USERNAME PASSWORD"
        ]


parseUserRecord :: ReadM Auth.Simple.UserRecord
parseUserRecord = eitherReader $ \s ->
  case splitOn "," s of
    [u, p] -> Right $ Auth.Simple.UserRecord u p
    _      -> Left "Expected USERNAME and PASSWORD separated by space"


port :: Parser Int
port = option auto
     $ mconcat
     $ [ long "port"
       , metavar "PORT"
       , help "port filehub runs on"
       ]


theme :: Parser Theme
theme = option auto
      $ mconcat
      $ [ long "theme"
        , metavar "THEME"
        , help "dark, light"
        ]


-- | Nothing when no -v is given, so it doesn't override the config file.
verbosity :: Parser (Maybe LogLevel)
verbosity = toVerbosity . length <$> many (flag' () (short 'v' <> help "Increase verbosity"))
  where
    toVerbosity 0 = Nothing
    toVerbosity n = Just (level n)
    level :: Int -> LogLevel
    level 1 = LogAttention
    level 2 = LogInfo
    level _ = LogTrace


-- | `flag'` rather than `switch`: absent must be Nothing, not False, otherwise
-- the CLI would silently turn off `readonly = true` from the config file.
trustProxy :: Parser Bool
trustProxy = flag' True
           $ mconcat
           $ [ long "trust-proxy"
             , help "Filehub is behind a reverse proxy: take clients' addresses from X-Forwarded-For"
             ]


readonly :: Parser Bool
readonly = flag' True
         $ mconcat
         $ [ long "readonly"
           , help "Enable read only mode"
           ]


configFilePath :: Parser FilePath
configFilePath = option str
               $ mconcat
               $ [ long "config"
                 , metavar "PATH"
                 , help "Config file (can be specified multiple times; later files override scalars, lists concatenate)"
                 ]


statePath :: Parser (Maybe FilePath)
statePath = optional $ option str
          $ mconcat
          $ [ long "state"
            , metavar "PATH"
            , help "The state file (SQLite): settings made in the UI, sessions, share links, history. Default: $XDG_STATE_HOME/filehub/filehub.db; :memory: keeps nothing"
            ]


locale :: Parser Locale
locale = option auto
      $ mconcat
      $ [ long "locale"
        , metavar "LOCALE"
        , help "default en. en | zh_cn | zh_tw | zh_hk | es | fr | de | kr | ru | pt | it"
        ]


pluginJsFile :: Parser FilePath
pluginJsFile = option str
             $ mconcat
             $ [ long "plugin-js"
               , metavar "PATH"
               , help "JavaScript plugin file (can be specified multiple times)"
               ]


config :: Parser (Config Maybe)
config =
  Config
  <$> optional port
  <*> optional theme
  <*> verbosity
  <*> optional readonly
  <*> optional locale
  <*> pure Nothing
  <*> pure Nothing
  <*> (pure mempty <|> (Targets <$> some targetConfig))
  <*> simpleAuthUserRecords
  <*> pure mempty
  <*> pure mempty
  <*> many pluginJsFile
  <*> pure []   -- JavaScript added in Settings: only in an export of it
  <*> pure []   -- backend plugins: config files only
  <*> pure Nothing   -- the state file: --state, given apart (Options.statePath)
  <*> optional trustProxy
  <*> pure []   -- admins: config files only


options :: Parser Options
options = Options <$> config <*> many configFilePath <*> statePath


parseOptions :: IO Options
parseOptions = execParser opts
  where
    opts = info (options <**> helper) $
      mconcat
      [ fullDesc
      , progDesc "Filehub"
      ]
