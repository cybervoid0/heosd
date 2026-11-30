module Remote (remote) where

import Control.Exception (Exception (displayException), Handler (Handler), catches, throwIO)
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
      line -> guarded (getDevice >>= (`run` line)) >> go getDevice

  run :: Device -> String -> IO ()
  run dev = \case
    ('s' : rest) -> findMany dev TrackKind (trim rest) >>= mapM_ (printTable . foundToRow)
    ('p' : 't' : query) -> find dev TrackKind (trim query)
    ('p' : 'a' : query) -> find dev AlbumKind (trim query)
    line -> fromMaybe (putStrLn help) $ lookup line (keys dev)

  find dev kind query = do
    found <- findOne dev kind query
    printTable . foundToRow $ found
    playItem dev found.target
  foundToRow f = (Just f.name, f.artist, f.album)

  guarded act =
    act
      `catches` [ Handler $ \(e :: CommandError) -> putStrLn (displayException e)
                , Handler $ \(e :: AvrError) -> putStrLn (displayException e)
                , Handler $ \(e :: ConnectionError) -> putStrLn (displayException e)
                ]

  printTable = putStrLn . T.unpack . parseRow

  printRes key = putStrLn . ((key <> ": ") <>) . show
  keys dev =
    [ ("off", turnOff dev)
    , ("on", turnOn dev)
    , ("+", volumeUp dev 1)
    , ("-", volumeDown dev 1)
    , (">", play dev)
    , ("||", pause dev)
    , ("[]", stop dev)
    , (">>", next dev)
    , ("<<", prev dev)
    , ("ps", getPlayState dev >>= printRes "State")
    , ("v", getVolume dev >>= printRes "Volume")
    ,
      ( "np"
      , getNowPlaying dev >>= \case
          Just track -> printTable . trackToRow $ track
          Nothing -> putStrLn "The player is idle"
      )
    , ("que", showQueue dev >>= mapM_ (printTable . trackToRow))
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

findOne :: Device -> SearchKind -> Text -> IO Found
findOne dev kind query =
  findMany dev kind query >>= \case
    [] -> throwIO (Unreadable "Search result is empty")
    (track : _) -> pure track

findMany :: Device -> SearchKind -> Text -> IO [Found]
findMany dev kind query = do
  sourceId <- findSource dev kind
  search dev sourceId kind query

findSource :: Device -> SearchKind -> IO SourceId
findSource dev kind = case getSearchable dev kind of
  [] -> throwIO $ Unreadable "No searchable source"
  (found : _) -> pure found
