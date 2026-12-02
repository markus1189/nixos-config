{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Exception (catch, onException, throwIO)
import Control.Monad (filterM, forM, forM_, when)
import qualified Data.ByteString as BS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time
import FrictionDigest
import FrictionDigest.Cli
import Options.Applicative
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getHomeDirectory, getModificationTime, removeFile, renameFile)
import System.FilePath (takeBaseName, (</>))
import System.Exit (exitFailure)
import System.IO (hClose, hPutStrLn, openBinaryTempFile, stderr)
import System.IO.Error (isDoesNotExistError)

main :: IO ()
main = do
  Opts host mode <- either (\e -> hPutStrLn stderr e >> exitFailure) pure =<< execParser opts
  tz <- getCurrentTimeZone
  today <- localDay . utcToLocalTime tz <$> getCurrentTime
  home <- getHomeDirectory
  let yesterday = addDays (-1) today
  case mode of
    PrintDay d -> do
      let day = fromMaybe yesterday d
      BS.putStr . TE.encodeUtf8 . render (T.pack home) day host . digest tz day =<< loadSince tz home day
    WriteDays ds -> do
      let days = if null ds then [yesterday, today] else ds
      sessions <- loadSince tz home (minimum days) -- one load serves every day
      forM_ days $ \d -> writeDay home host d (digest tz d sessions)

-- | Summarizes transcripts touched since local midnight of @d@, one after the
-- other. Transcripts are independent, so @pooledForConcurrently@ (unliftio,
-- -threaded) would parallelize this; measured 2026-11-20 on p1g8 at -N4: half
-- the wall time for 31% more CPU and 16 MiB more memory, a bad trade for an
-- hourly background job.
loadSince :: TimeZone -> FilePath -> Day -> IO [(Text, Summary)]
loadSince tz home d = do
  files <- filterM (fmap ((>= d) . localDay . utcToLocalTime tz) . getModificationTime) =<< transcripts (home </> ".claude/projects")
  forM files $ \f -> do
    s <- summarizeFile (localTimeToUTC tz (LocalTime d midnight)) f
    when (sumDrift s > 0) $
      hPutStrLn stderr ("warn: " <> show (sumDrift s) <> " assistant records mentioning Friction did not decode in " <> f)
    pure (T.pack (takeBaseName f), s)

-- Bytes, not Data.Text.IO: the output must not depend on the unit's locale.
writeDay :: FilePath -> Text -> Day -> [Session] -> IO ()
writeDay home host d ss = do
  let dir = home </> "Stuff" </> formatTime defaultTimeLocale "%Y-%m" d </> formatTime defaultTimeLocale "%d-" d <> T.unpack host
      out = dir </> "autogen" </> "autogen-friction-digest.md"
      new = render (T.pack home) d host ss
  dirExists <- doesDirectoryExist dir
  old <- (Just . TE.decodeUtf8Lenient <$> BS.readFile out) `catch` \e -> if isDoesNotExistError e then pure Nothing else throwIO e
  case writeAction dirExists old new ss of
    NoFriction -> pure ()
    Unchanged -> pure ()
    DirMissing -> hPutStrLn stderr ("warn: " <> dir <> " missing, not created (stuff-today's job)")
    Write -> do
      -- Temp file in the same dir, then rename: Syncthing never sees half a digest.
      -- Unique name: a manual run racing the timer must not share one temp file.
      createDirectoryIfMissing False (dir </> "autogen")
      (tmp, h) <- openBinaryTempFile (dir </> "autogen") "autogen-friction-digest.tmp"
      (BS.hPut h (TE.encodeUtf8 new) >> hClose h >> renameFile tmp out)
        `onException` (hClose h >> removeFile tmp `catch` \(_ :: IOError) -> pure ())
      putStrLn ("wrote " <> out)
