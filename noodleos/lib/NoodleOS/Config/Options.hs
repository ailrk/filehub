-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- This module implements the command line option parser. Config generated from
-- the option parser will be combined with Config generated from the config file
-- to create the final `Config`.
module NoodleOS.Config.Options (parseOptions , Options(..)) where

import NoodleOS.Prelude
import NoodleOS.Config
import NoodleOS.Auth.Types qualified as Auth.Simple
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
  , flag'
  , short
  , execParser
  , info, (<**>)
  , helper
  , fullDesc
  , progDesc
  , optional
  )
import NoodleOS.Theme (Theme (..))
import Data.List.Split (splitOn)
import NoodleOS.Locale (Locale (..))
import NoodleOS.Backend (Backend(..), Field(..), SomeBackend(..), backends)
import Text.Toml (TomlValue(..))
import Log (LogLevel (..))


data Options = Options
  { optionConfig      :: Config Maybe
  , configFiles       :: [FilePath]
  -- ^ Paths of toml configuration files (merged in order, last wins for scalars).
  , statePath         :: Maybe FilePath
  -- ^ The state file (SQLite): what Settings changes, sessions, share links...
  , recover           :: Bool
  -- ^ --recover: the setup secret makes one more admin.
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


-- | Started to get back in: the setup secret makes one more admin.
recover :: Parser Bool
recover = switch $ mconcat
  [ long "recover"
  , help "Let the setup secret make one more admin (for a forgotten password)"
  ]


port :: Parser Int
port = option auto
     $ mconcat
     $ [ long "port"
       , metavar "PORT"
       , help "port noodleos runs on"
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
             , help "noodleOS is behind a reverse proxy: take clients' addresses from X-Forwarded-For"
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
            , help "The state file (SQLite): settings made in the UI, sessions, share links, history. Default: $XDG_STATE_HOME/noodleos/noodleos.db; :memory: keeps nothing"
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
  <*> pure mempty
  <*> pure mempty
  <*> many pluginJsFile
  <*> pure []   -- JavaScript added in Settings: only in an export of it
  <*> pure []   -- backend plugins: config files only
  <*> pure Nothing   -- the state file: --state, given apart (Options.statePath)
  <*> optional trustProxy
  <*> pure Nothing   -- the setup secret: config files or the environment, not a flag (flags show in process lists)


options :: Parser Options
options = Options <$> config <*> many configFilePath <*> statePath <*> recover


parseOptions :: IO Options
parseOptions = execParser opts
  where
    opts = info (options <**> helper) $
      mconcat
      [ fullDesc
      , progDesc "noodleOS"
      ]
