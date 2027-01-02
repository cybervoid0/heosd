-- | Which music service is searched: the one the agent names, or the
--   default one, which the user chooses by word of mouth and heosd
--   remembers.
--
-- People sign in to a service in the HEOS app. The protocol has no way to
-- do it, so heosd can only tell who is missing.
module Heosd.Service (
  DefaultService (..),
  keptIn,
  searchOn,
  servicesText,
  setDefault,
) where

import Control.Exception (IOException, bracketOnError, throwIO)
import Control.Monad (filterM, mfilter, void)
import Control.Monad.Reader (liftIO)
import Data.Bool (bool)
import Data.List (find)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as Utf8
import Heos.Device (DeviceM)
import Heos.Error (CommandError (..))
import Heos.Logger (Logger (..), Severity (Warn))
import Heos.Operations (getServices, isSignedIn, search)
import Heos.Types (Found, MusicSource (..), SearchKind (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath (takeDirectory)
import System.IO (hClose, openTempFile)
import UnliftIO (catch, catchIO, displayException)

-- | The default service, by its name in the HEOS app, such as "Tidal".
data DefaultService = DefaultService
  { recall :: IO (Maybe Text)
  , remember :: Text -> IO Bool
  -- ^ Whether it could be written down.
  }

-- | The name is the only line of this file. It is not the user's config:
--   heosd writes here by itself. Trouble with the file goes to the log, and
--   music can still be searched on a service named outright.
keptIn :: Logger -> FilePath -> DefaultService
keptIn logger path = DefaultService{recall, remember}
 where
  recall = (doesFileExist path >>= bool (pure Nothing) (firstLine <$> Utf8.readFile path)) `catchIO` trouble Nothing
  firstLine = mfilter (not . T.null) . Just . T.strip
  -- Another heosd may be reading the file: it finds the old name there or
  -- the new one, never half of it.
  remember name = (True <$ write name) `catchIO` trouble False
  write name = do
    createDirectoryIfMissing True (takeDirectory path)
    bracketOnError (openTempFile (takeDirectory path) "service") (\(temp, h) -> hClose h >> removeFile temp) $ \(temp, h) -> do
      Utf8.hPutStrLn h name
      hClose h
      renameFile temp path
  trouble :: a -> IOException -> IO a
  trouble instead e = instead <$ logger.logAt Warn ("The default music service: " <> displayException e)

-- | Search the service with this name, or the default one. Left is what to
--   tell the agent when there is nowhere to search.
searchOn :: DefaultService -> Maybe Text -> SearchKind -> Text -> DeviceM (Either Text (MusicSource, [Found]))
searchOn saved wanted kind query = maybe (defaultOne saved) named wanted >>= either (pure . Left) searched
 where
  searched service =
    (Right . (service,) <$> search service.sid kind query) `catch` \case
      NotSignedIn -> pure . Left $ notSignedIn service
      NotSearchable -> pure . Left $ service.name <> " cannot be searched for " <> plural <> "."
      e -> liftIO (throwIO e)
  plural = case kind of
    ArtistKind -> "artists"
    AlbumKind -> "albums"
    TrackKind -> "tracks"
    PlaylistKind -> "playlists"

-- | One of the services of this device, in any letter case.
named :: Text -> DeviceM (Either Text MusicSource)
named wanted = pick <$> getServices
 where
  pick services = maybe (Left (unknown services)) Right (called wanted services)
  unknown [] = noServices
  unknown services =
    "No music service \"" <> wanted <> "\" can be searched here. " <> offered services <> " Spotify and Amazon Music do not let HEOS search them: the user plays those from the phone."

called :: Text -> [MusicSource] -> Maybe MusicSource
called wanted = find ((== T.toCaseFold wanted) . T.toCaseFold . (.name))

-- | The one remembered. When there is none yet, and somebody is signed in to
--   a single service, it is that one from now on. Of several the user
--   chooses.
defaultOne :: DefaultService -> DeviceM (Either Text MusicSource)
defaultOne saved = do
  services <- getServices
  liftIO saved.recall >>= \name -> case name >>= (`called` services) of
    Just service -> pure (Right service)
    Nothing ->
      filterM (isSignedIn . (.sid)) services >>= \case
        [service] -> Right service <$ liftIO (void (saved.remember service.name))
        [] | null services -> pure $ Left noServices
        [] -> pure . Left $ "Nobody is signed in to a music service on this device. " <> howToSignIn <> " " <> offered services
        several -> pure . Left $ "Somebody is signed in to several music services: " <> names several <> ". Ask the user which one is to be the default and give it to heos_services as makeDefault. Or name one as service, for this call only."

-- | The services of this device, one per line: whether somebody is signed in,
--   and which one is the default.
servicesText :: DefaultService -> DeviceM Text
servicesText saved =
  getServices >>= \case
    [] -> pure noServices
    services -> do
      chosen <- (>>= (`called` services)) <$> liftIO saved.recall
      signedIn <- traverse (isSignedIn . (.sid)) services
      let line service here = service.name <> ": " <> (if here then "signed in" else "nobody is signed in") <> (if Just service.sid == ((.sid) <$> chosen) then ", the default" else "") <> "."
      pure . T.intercalate "\n" $
        zipWith line services signedIn
          <> ["No default is chosen yet." | isNothing chosen]
          <> [howToSignIn | not (and signedIn)]

-- | Remember this service as the default, if somebody is signed in to it.
setDefault :: DefaultService -> Text -> DeviceM (Either Text Text)
setDefault saved wanted = named wanted >>= either (pure . Left) choose
 where
  choose service =
    isSignedIn service.sid >>= \case
      False -> pure . Left $ notSignedIn service <> " The default stays as it was."
      True -> answer service <$> liftIO (saved.remember service.name)
  answer service written
    | written = Right $ service.name <> " is searched by default from now on."
    | otherwise = Left "The choice could not be saved: the log of heosd says why. Name the service in every call instead."

notSignedIn :: MusicSource -> Text
notSignedIn service = "Nobody is signed in to " <> service.name <> " on this device. " <> howToSignIn

howToSignIn :: Text
howToSignIn = "The user signs in to a service in the HEOS app on the phone; heosd cannot do it."

offered :: [MusicSource] -> Text
offered services = "There are: " <> names services <> "."

noServices :: Text
noServices = "The device has no music service that can be searched."

names :: [MusicSource] -> Text
names = T.intercalate ", " . map (.name)
