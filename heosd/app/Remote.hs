module Remote (remote) where

import Control.Exception (Exception (displayException), Handler (Handler), catches)
import Control.Monad.IO.Class (liftIO)
import Data.Bool (bool)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Heos

{- import Remote (remote)

import Settings (loadParams)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  params <- loadParams
  remote params -}

-- CLI Remote controller
remote :: DeviceParams -> IO ()
remote params = do
  putStrLn $ "HEOS remote controller\n" <> help
  withSupervised params go
 where
  go getDevice =
    getLine >>= \case
      "q" -> pure ()
      line -> guarded (getDevice >>= \dev -> runApp dev (run line)) >> go getDevice

  run :: String -> DeviceM ()
  run = \case
    ('s' : rest) -> searchHere TrackKind (trim rest) >>= mapM_ (printTable . foundToRow)
    ('p' : 't' : query) -> find TrackKind (trim query)
    ('p' : 'a' : query) -> find AlbumKind (trim query)
    line -> fromMaybe (say help) $ lookup line keys

  find kind query =
    searchHere kind query >>= \case
      [] -> say "Nothing found"
      found : _ -> do
        printTable . foundToRow $ found
        playAll [found.target] >>= sayStarted

  -- The first service somebody is signed in to.
  searchHere kind query =
    getServices >>= firstSignedIn >>= \case
      Nothing -> [] <$ say "Nobody is signed in to a music service"
      Just service -> search service.sid kind query
  firstSignedIn = \case
    [] -> pure Nothing
    service : rest -> isSignedIn service.sid >>= bool (firstSignedIn rest) (pure (Just service))

  sayStarted started = say $ if started then "Playing" else "Playback has not started"

  foundToRow f = (Just f.name, f.artist, f.album)

  guarded act =
    act
      `catches` [ Handler $ \(e :: CommandError) -> putStrLn (displayException e)
                , Handler $ \(e :: AvrError) -> putStrLn (displayException e)
                , Handler $ \(e :: ConnectionError) -> putStrLn (displayException e)
                ]

  say :: String -> DeviceM ()
  say = liftIO . putStrLn

  printTable = say . T.unpack . parseRow

  printRes key = say . ((key <> ": ") <>) . show

  keys :: [(String, DeviceM ())]
  keys =
    [ ("off", turnOff)
    , ("on", turnOn)
    , ("+", volumeUp 1)
    , ("-", volumeDown 1)
    , (">", play >>= sayStarted)
    , ("||", pause)
    , ("[]", stop)
    , (">>", next)
    , ("<<", prev)
    , ("ps", getPlayState >>= printRes "State")
    , ("v", getVolume >>= printRes "Volume")
    ,
      ( "np"
      , getNowPlaying >>= \case
          Just track -> printTable . trackToRow $ track
          Nothing -> say "The player is idle"
      )
    , ("que", showQueue >>= mapM_ (printTable . trackToRow))
    ]

  trackToRow t = (Just t.song, Just t.artist, Just t.album)

  help = "Commands: on ‧ off ‧ > ‧ || ‧ >> ‧ << ‧ + ‧ - ‧ v (volume) ‧ ps (play state) ‧ np (now playing) ‧ s <query> (search) ‧ pt <query> (play track) ‧ pa <query> (play album) ‧ que (tracks queue) ‧ q (quit)"

parseRow :: (Maybe Text, Maybe Text, Maybe Text) -> Text
parseRow (track, artist, album) = T.intercalate " ‧ " . map joinPair $ table
 where
  joinPair (key, val) = key <> ": " <> showMaybe val
  showMaybe = fromMaybe "unknown"
  table =
    [ ("artist", artist)
    , ("track", track)
    , ("album", album)
    ]

trim :: String -> Text
trim = T.strip . T.pack
