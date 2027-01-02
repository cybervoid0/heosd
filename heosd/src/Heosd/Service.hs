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
import Control.Monad (mfilter, void)
import Control.Monad.Reader (liftIO)
import Data.Bifunctor (first)
import Data.Bool (bool)
import Data.ByteString qualified as BS
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Text.IO.Utf8 qualified as Utf8
import Heos.Device (DeviceM)
import Heos.Error (CommandError (..))
import Heos.Logger (Logger (..), Severity (Warn))
import Heos.Operations (findService, getServices, isSignedIn, search)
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
  recall = (doesFileExist path >>= bool (pure Nothing) (firstLine . decodeUtf8Lenient <$> BS.readFile path)) `catchIO` trouble Nothing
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
named wanted = first unknown <$> findService wanted
 where
  unknown [] = noServices
  unknown services =
    "No music service \"" <> wanted <> "\" can be searched here. " <> offered services <> " Spotify and Amazon Music do not let HEOS search them: the user plays those from the phone."

-- | The one remembered. When there is none yet, and somebody is signed in to
--   a single service, it is that one from now on. Of several the user
--   chooses, and nothing else ever takes the place of what was chosen.
defaultOne :: DefaultService -> DeviceM (Either Text MusicSource)
defaultOne saved = liftIO saved.recall >>= maybe onlyOne (\name -> first (gone name) <$> findService name)
 where
  gone _ [] = noServices
  gone name services = missing name <> " " <> offered services <> " Try again in a minute, or ask the user which one to use instead."
  onlyOne =
    getServices >>= \case
      [] -> pure $ Left noServices
      services -> do
        answers <- traverse signIn services
        let those answer = [service | (service, a) <- zip services answers, a == answer]
        case (those SignedIn, those NoAnswer) of
          ([service], []) -> Right service <$ liftIO (void (saved.remember service.name))
          -- The user may be signed in to the silent one as well: not to be
          -- settled for good today.
          ([service], _) -> pure $ Right service
          ([], []) -> pure . Left $ "Nobody is signed in to a music service on this device. " <> howToSignIn <> " " <> offered services
          ([], silent) -> pure . Left $ "No music service can be searched right now. Without an answer: " <> names silent <> ". Try again in a minute."
          (several, _) -> pure . Left $ "Somebody is signed in to several music services: " <> names several <> ". Ask the user which one is to be the default and give it to heos_services as makeDefault. Or name one as service, for this call only."

data SignIn = SignedIn | Nobody | NoAnswer deriving (Eq)

-- One service in trouble does not keep the others from being found. What the
-- trouble is goes to the log with the command.
signIn :: MusicSource -> DeviceM SignIn
signIn service = (bool Nobody SignedIn <$> isSignedIn service.sid) `catch` \(_ :: CommandError) -> pure NoAnswer

missing :: Text -> Text
missing name = "The default music service, " <> name <> ", cannot be searched on this device now."

-- | The services of this device, one per line: whether somebody is signed in,
--   and which one is the default.
servicesText :: DefaultService -> DeviceM Text
servicesText saved =
  getServices >>= \case
    [] -> pure noServices
    services -> do
      chosen <- liftIO saved.recall
      answers <- traverse signIn services
      theDefault <- maybe (pure Nothing) (fmap (either (const Nothing) (Just . (.sid))) . findService) chosen
      let line service answer = service.name <> ": " <> inWords answer <> (if Just service.sid == theDefault then ", the default" else "") <> "."
      pure . T.intercalate "\n" $
        zipWith line services answers
          <> [maybe "No default is chosen yet." missing chosen | isNothing theDefault]
          <> [howToSignIn | Nobody `elem` answers]
 where
  inWords = \case
    SignedIn -> "signed in"
    Nobody -> "nobody is signed in"
    NoAnswer -> "does not answer now"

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
