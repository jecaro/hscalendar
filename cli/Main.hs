module Main where

import App.App (App, HasConfig (..), HasConnPool (..), initAppAndRun)
import App.CommandLine (Cmd, Options (..), cmd, options)
import Options.Applicative
  ( Parser,
    ParserInfo,
    execParser,
    helper,
    idm,
    info,
    (<**>),
  )
import RIO
import RIO.Process (HasProcessContext (..), ProcessContext, mkDefaultProcessContext)
import Run (run)

-- | The common app plus what is needed to start the editor
data CliApp = CliApp
  { caApp :: !App,
    caProcessContext :: !ProcessContext
  }

appL :: Lens' CliApp App
appL = lens caApp (\x y -> x {caApp = y})

instance HasLogFunc CliApp where
  logFuncL = appL . logFuncL

instance HasConnPool CliApp where
  connPoolL = appL . connPoolL

instance HasConfig CliApp where
  configL = appL . configL

instance HasProcessContext CliApp where
  processContextL = lens caProcessContext (\x y -> x {caProcessContext = y})

optionsAndCmd :: Parser (Options, Cmd)
optionsAndCmd = curry id <$> options <*> cmd

optionsInfo :: ParserInfo (Options, Cmd)
optionsInfo = info (optionsAndCmd <**> helper) idm

-- | Main function
main :: IO ()
main = do
  -- Parse command line
  (Options verbose level, cmd') <- execParser optionsInfo
  initAppAndRun verbose level $ do
    pc <- mkDefaultProcessContext
    mapRIO (`CliApp` pc) (run cmd')
