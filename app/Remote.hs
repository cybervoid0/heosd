module Remote (remote) where

import Control.Exception (Exception (displayException), Handler (Handler), catches, throwIO)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Heos

-- Стенд
remote :: DeviceParams -> IO ()
remote params = do
  putStrLn $ "HEOS remote controller\n" <> help
  withSupervised params go
 where
  go getDevice =
    getLine >>= \case
      "q" -> pure ()
      line -> guarded (getDevice >>= \dev -> runDevice dev (run line)) >> go getDevice

  run :: String -> DeviceM ()
  run = \case
    ('s' : rest) -> findMany TrackKind (trim rest) >>= mapM_ (printTable . foundToRow)
    ('p' : 't' : query) -> find TrackKind (trim query)
    ('p' : 'a' : query) -> find AlbumKind (trim query)
    line -> fromMaybe (say help) $ lookup line keys

  find kind query = do
    found <- findOne kind query
    printTable . foundToRow $ found
    playItem found.target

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
    , (">", play)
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

-- | Search without naming the source: findSource picks it.
findMany :: SearchKind -> Text -> DeviceM [Found]
findMany kind query =
  whereToSearch kind >>= \case
    Just (sourceId, scid) -> search sourceId scid query
    Nothing -> pure mempty

-- | The first result of findMany; Unreadable when nothing is found.
findOne :: SearchKind -> Text -> DeviceM Found
findOne kind query =
  findMany kind query >>= \case
    [] -> liftIO (throwIO (Unreadable "Search result is empty"))
    (track : _) -> pure track
