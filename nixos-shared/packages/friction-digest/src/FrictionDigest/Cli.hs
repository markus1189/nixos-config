-- | Command line. A library module so the test suite can drive the real parser.
module FrictionDigest.Cli (Mode (..), Opts (..), opts, parseArgs) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Options.Applicative

data Mode = PrintDay (Maybe Day) | WriteDays [Day]
  deriving (Eq, Show)

data Opts = Opts Text Mode
  deriving (Eq, Show)

-- One --date option shared by both modes: two alternatives each defining
-- --date made optparse commit to the first (--write) branch, so a print-only
-- --date always failed with "Missing: --write".
opts :: ParserInfo (Either String Opts)
opts =
  info
    (fmap <$> (Opts <$> hostOpt) <*> (toMode <$> writeOpt <*> many dateOpt) <**> helper)
    (fullDesc <> progDesc "Collect verbatim Friction lists from Claude Code transcripts")
  where
    toMode True ds = Right (WriteDays ds)
    toMode False [] = Right (PrintDay Nothing)
    toMode False [d] = Right (PrintDay (Just d))
    toMode False _ = Left "without --write, give at most one --date"
    writeOpt = switch (long "write" <> help "(over)write ~/Stuff/YYYY-MM/DD-<host>/autogen/autogen-friction-digest.md for the --date days, default yesterday and today")
    dateOpt = option (eitherReader parseDay) (long "date" <> metavar "YYYY-MM-DD" <> help "day to print (default: yesterday); with --write repeatable")
    parseDay s = maybe (Left ("not a YYYY-MM-DD date: " <> s)) Right (parseTimeM False defaultTimeLocale "%F" s)
    hostOpt = T.pack <$> strOption (long "host" <> metavar "TAG" <> help "host tag in DD-<host> (config.my.hostTag)")

-- | Pure parse, for tests.
parseArgs :: [String] -> Maybe (Either String Opts)
parseArgs = getParseResult . execParserPure defaultPrefs opts
