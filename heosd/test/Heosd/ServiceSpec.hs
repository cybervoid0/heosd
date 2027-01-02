-- | Which music service is searched: the one named, the default one, or the
--   only one somebody is signed in to. And the file that keeps the default.
module Heosd.ServiceSpec (spec) where

import Control.Exception (bracket, bracket_)
import Control.Monad (forM_, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Either (isLeft)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Heos.Device (DeviceEnv)
import Heos.FakeDevice (commandPath, commandQuery, doing, failReply, fixture, scripted, sent, withCatalogue, withLive)
import Heos.Internal (Catalogue (..))
import Heos.Logger (capturing)
import Heos.Types (MusicSource (..), SearchCriterion (..), SearchKind (..), SourceId (..))
import Heosd.Service
import System.Directory (createDirectory, getTemporaryDirectory, listDirectory, removeDirectoryRecursive, removeFile)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

-- The default service kept in memory: what it starts with, and a way to see
-- what it became.
inMemory :: Maybe Text -> IO (DefaultService, IO (Maybe Text))
inMemory start = do
  ref <- newIORef start
  pure (DefaultService{recall = readIORef ref, remember = \name -> True <$ writeIORef ref (Just name)}, readIORef ref)

-- A device with Deezer (5), Tidal (10) and Qobuz (30), and somebody signed in
-- to these of them. TuneIn and Amazon are there as well, as on a real one.
signedInTo :: [Int] -> IO (ByteString -> ByteString)
signedInTo sids = do
  results <- fixture "search_ok_computer.json"
  pure $ \line ->
    if
      | commandPath line /= "browse/search" -> scripted [] line
      | any (\sid -> ("sid=" <> BC.pack (show sid) <> "&") `BS.isPrefixOf` commandQuery line) sids -> results
      | otherwise -> failReply "browse/search" "eid=12&text=System error&syserrno=-1061"

-- The same device, but this service does not work.
inTrouble :: Int -> (ByteString -> ByteString) -> ByteString -> ByteString
inTrouble sid reply line
  | commandPath line == "browse/search" && ("sid=" <> BC.pack (show sid) <> "&") `BS.isPrefixOf` commandQuery line = failReply "browse/search" "eid=12&text=System error&syserrno=-9"
  | otherwise = reply line

threeServices :: DeviceEnv -> IO DeviceEnv
threeServices = withCatalogue $ \c ->
  let ofTidal = Map.findWithDefault [] (SourceId 10) c.criteria
   in c{criteria = foldr (\sid -> Map.insert (SourceId sid) ofTidal) c.criteria [5, 30]}

-- What a search for "x" came to: the service and the number of results, or
-- the words for the agent; then the sources that were asked, and the default
-- after it.
searchFor :: [Int] -> Maybe Text -> Maybe Text -> IO (Either Text (Text, Int), [ByteString], Maybe Text)
searchFor signedIn start wanted = signedInTo signedIn >>= \reply -> searchWith reply start wanted

-- The same on a device that answers like this.
searchWith :: (ByteString -> ByteString) -> Maybe Text -> Maybe Text -> IO (Either Text (Text, Int), [ByteString], Maybe Text)
searchWith reply start wanted = do
  (saved, now) <- inMemory start
  (result, cmds) <- withLive reply (threeServices >=> doing (searchOn saved wanted TrackKind "x"))
  (fmap (\(service, found) -> (service.name, length found)) result,[BC.takeWhile (/= '&') query | ("browse/search", query) <- sent cmds],) <$> now

-- A directory of its own for a test. The system thinks of a name nobody has
-- by making a file with it.
inEmptyDirectory :: (FilePath -> IO a) -> IO a
inEmptyDirectory act = do
  parent <- getTemporaryDirectory
  bracket (openTempFile parent "heosd-service" >>= \(path, h) -> path <$ hClose h) removeFile $ \path ->
    let dir = path <> ".d" in bracket_ (createDirectory dir) (removeDirectoryRecursive dir) (act dir)

spec :: Spec
spec = describe "Heosd.Service" $ do
  describe "searchOn" $ do
    it "searches the service named, in any letter case, and leaves the default as it was" $
      searchFor [10, 30] (Just "Tidal") (Just "qobuz") `shouldReturn` (Right ("Qobuz", 50), ["sid=30"], Just "Tidal")

    it "searches the default when none is named, and asks nobody else" $
      searchFor [10, 30] (Just "Qobuz") Nothing `shouldReturn` (Right ("Qobuz", 50), ["sid=30"], Just "Qobuz")

    -- One service, as most people have: nothing to choose. The three small
    -- searches find it, and the next time it is known.
    it "with no default, takes the only service somebody is signed in to, and remembers it" $
      searchFor [30] Nothing Nothing `shouldReturn` (Right ("Qobuz", 50), ["sid=5", "sid=10", "sid=30", "sid=30"], Just "Qobuz")

    it "with no default and several to choose from, has the agent ask the user" $ do
      (result, _, now) <- searchFor [10, 30] Nothing Nothing
      result `shouldSatisfy` saying ["Tidal, Qobuz", "Ask the user", "makeDefault"]
      now `shouldBe` Nothing

    it "says so when nobody is signed in anywhere" $ do
      (result, _, now) <- searchFor [] Nothing Nothing
      result `shouldSatisfy` saying ["Nobody is signed in to a music service", "HEOS app", "Deezer, Tidal, Qobuz"]
      now `shouldBe` Nothing

    -- The user signed out, or the subscription ended. Another service is not
    -- searched in its place: that is for the user to say.
    it "says so when nobody is signed in to the default any more" $ do
      (result, asked, now) <- searchFor [30] (Just "Tidal") Nothing
      result `shouldSatisfy` saying ["Nobody is signed in to Tidal", "HEOS app"]
      asked `shouldBe` ["sid=10"]
      now `shouldBe` Just "Tidal"

    it "names what there is when the service is not on the device" $
      forM_ ["Spotify", "Amazon", "TuneIn"] $ \name -> do
        (result, asked, _) <- searchFor [10] (Just "Tidal") (Just name)
        result `shouldSatisfy` saying ["\"" <> name <> "\"", "There are: Deezer, Tidal, Qobuz."]
        asked `shouldBe` []

    -- The service is in trouble, or heosd moved to another device. What the
    -- user chose is not replaced behind their back.
    it "says so when the device does not have the default, and keeps it" $ do
      (result, asked, now) <- searchFor [10] (Just "Napster") Nothing
      result `shouldSatisfy` saying ["Napster, cannot be searched", "There are: Deezer, Tidal, Qobuz.", "ask the user"]
      asked `shouldBe` []
      now `shouldBe` Just "Napster"

    -- Deezer is down. Tidal plays, but is not remembered: the user may be
    -- signed in to Deezer as well.
    it "one service in trouble does not keep the others from being found" $ do
      reply <- signedInTo [10]
      (result, _, now) <- searchWith (inTrouble 5 reply) Nothing Nothing
      result `shouldBe` Right ("Tidal", 50)
      now `shouldBe` Nothing

    it "does not say that nobody is signed in when a service only gave no answer" $ do
      reply <- signedInTo []
      (result, _, _) <- searchWith (inTrouble 5 reply) Nothing Nothing
      result `shouldSatisfy` saying ["Without an answer: Deezer.", "Try again"]

    -- SoundCloud has tracks only.
    it "says what the service cannot be searched for" $ do
      (saved, _) <- inMemory (Just "Tidal")
      let tracksOnly = withCatalogue (\c -> c{criteria = Map.map (filter (\k -> k.name == "Track")) c.criteria})
      (result, _) <- withLive (scripted []) (tracksOnly >=> doing (searchOn saved Nothing AlbumKind "x"))
      either id (const "") result `shouldBe` "Tidal cannot be searched for albums."

  describe "servicesText" $ do
    let listed signedIn start = do
          reply <- signedInTo signedIn
          (saved, _) <- inMemory start
          T.lines . fst <$> withLive reply (threeServices >=> doing (servicesText saved))

    it "tells where somebody is signed in, and which is the default" $
      listed [5, 10, 30] (Just "Tidal") `shouldReturn` ["Deezer: signed in.", "Tidal: signed in, the default.", "Qobuz: signed in."]

    it "tells how to sign in when somewhere nobody is, and that no default is chosen" $
      listed [10] Nothing
        `shouldReturn` ["Deezer: nobody is signed in.", "Tidal: signed in.", "Qobuz: nobody is signed in.", "No default is chosen yet.", "The user signs in to a service in the HEOS app on the phone; heosd cannot do it."]

    it "tells which one does not answer, and that the default is not there" $ do
      reply <- inTrouble 5 <$> signedInTo [10, 30]
      (saved, _) <- inMemory (Just "Napster")
      (text, _) <- withLive reply (threeServices >=> doing (servicesText saved))
      T.lines text `shouldBe` ["Deezer: does not answer now.", "Tidal: signed in.", "Qobuz: signed in.", "The default music service, Napster, cannot be searched on this device now."]

  describe "setDefault" $ do
    let choosing signedIn name = do
          reply <- signedInTo signedIn
          (saved, now) <- inMemory (Just "Tidal")
          (result, _) <- withLive reply (threeServices >=> doing (setDefault saved name))
          (result,) <$> now

    it "remembers the service by the name the device gives it" $
      choosing [10, 30] "QOBUZ" `shouldReturn` (Right "Qobuz is searched by default from now on.", Just "Qobuz")

    it "keeps the old one when nobody is signed in to the new one, or there is none" $
      forM_ ["Deezer", "Spotify"] $ \name -> do
        (result, now) <- choosing [10, 30] name
        result `shouldSatisfy` isLeft
        now `shouldBe` Just "Tidal"

    it "does not say it is done when it could not be saved" $ do
      reply <- signedInTo [10]
      (result, _) <- withLive reply (threeServices >=> doing (setDefault DefaultService{recall = pure Nothing, remember = \_ -> pure False} "Tidal"))
      result `shouldSatisfy` isLeft

  describe "the file" $ do
    it "is made with its directory, and gives back what was written last" $ inEmptyDirectory $ \dir -> do
      (logger, complaints) <- capturing
      let saved = keptIn logger (dir </> "state" </> "service")
      saved.recall `shouldReturn` Nothing
      mapM saved.remember ["Tidal", "Qobuz"] `shouldReturn` [True, True]
      saved.recall `shouldReturn` Just "Qobuz"
      -- No temporary files are left behind.
      listDirectory (dir </> "state") `shouldReturn` ["service"]
      complaints `shouldReturn` []

    it "an empty one is no choice" $ inEmptyDirectory $ \dir -> do
      writeFile (dir </> "service") "\n"
      (keptIn mempty (dir </> "service")).recall `shouldReturn` Nothing

    -- Saved by Notepad in an encoding of its own, say. The name is then no
    -- service, and the user is asked.
    it "one that is not text does not end the call" $ inEmptyDirectory $ \dir -> do
      BS.writeFile (dir </> "service") "\xFF\xFET\0"
      name <- (keptIn mempty (dir </> "service")).recall
      fmap T.length name `shouldSatisfy` (/= Nothing)

    -- There is a file where the directory should be.
    it "trouble with it is a warning in the log, not the end of the call" $ inEmptyDirectory $ \dir -> do
      writeFile (dir </> "state") ""
      (logger, complaints) <- capturing
      (keptIn logger (dir </> "state" </> "service")).remember "Tidal" `shouldReturn` False
      length <$> complaints `shouldReturn` 1
 where
  saying parts = either (\text -> all (`T.isInfixOf` text) parts) (const False)
