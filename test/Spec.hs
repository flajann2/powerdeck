{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Codec.Picture
import Control.Concurrent
import Control.Concurrent.Async (race_, wait)
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Aeson (decodeStrict)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (toList)
import Data.IORef
import Data.List qualified
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as M
import Data.Maybe (isNothing, listToMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text (isInfixOf, isSuffixOf, pack)
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime (..), fromGregorian)
import Data.Word (Word8)
import Network.Socket qualified as N
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import System.Directory
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Posix.Signals (raiseSignal, sigHUP, sigTERM)
import System.FilePath (takeFileName, (</>))
import System.IO (IOMode (ReadWriteMode), hClose, hFlush)
import System.Process (readProcess)
import System.Timeout (timeout)
import Test.Hspec hiding (Spec, around)
import Text.Printf (printf)

import PowerDeck
import PowerDeck.Autostart
import PowerDeck.Bundle
import PowerDeck.Command
import PowerDeck.Daemon
import PowerDeck.Deck
import PowerDeck.Focus
import PowerDeck.Gallery
import PowerDeck.Image
import PowerDeck.Image.Cache qualified as Cache
import PowerDeck.Image.Cairo
import PowerDeck.Image.Resize
import PowerDeck.Import
import PowerDeck.Keystrokes qualified as K
import PowerDeck.Layout
import PowerDeck.Mirror
import PowerDeck.Model
import PowerDeck.Protocol
import PowerDeck.Settings
import PowerDeck.Station
import PowerDeck.Steam
import PowerDeck.Transport
import PowerDeck.Zip

main :: IO ()
main = do
  setLocaleEncoding utf8
  makeAbsolute "dist-newstyle/cache-home" >>= setEnv "XDG_CACHE_HOME"
  commands <- lines <$> readFile (fixture "commands.txt")
  golden <- lines <$> readFile (fixture "protocol.txt")
  hspec $ do
    describe "reports match the Python library, byte for byte" $
      forM_ (M.toList (M.fromListWith (flip (<>)) [((w !! 0, w !! 1), [unwords (drop 2 w)]) | l <- golden, let w = words l])) $
        \((pid, what), expected) -> it (pid <> " " <> what) $ do
          let spec = maybe (error "unknown deck") id (specFor (read pid))
          map render (perform spec what) `shouldBe` expected

    -- Only the entry: turning it on or off for real would change the login of
    -- whoever runs the tests.
    describe "starting at login" $ do
      it "writes an entry that counts as on" $ do
        let entry = entryFor ["/usr/bin/powerdeck-ui", "--background"]
        entry `shouldSatisfy` isInfixOf "\nTryExec=/usr/bin/powerdeck-ui\nExec=/usr/bin/powerdeck-ui --background\n"
        entry `shouldSatisfy` entryStarts
      it "sees when a desktop has switched one off" $ do
        entryStarts "[Desktop Entry]\nHidden=true\n" `shouldBe` False
        entryStarts "[Desktop Entry]\nX-GNOME-Autostart-enabled = false\n" `shouldBe` False
        entryStarts "[Desktop Entry]\nHidden=false\nX-GNOME-Autostart-enabled=true\n" `shouldBe` True
      it "quotes what desktop entries would trip over" $
        commandLine ["/home/a b/100%/$x\\y", "--background"]
          `shouldBe` "\"/home/a b/100%%/\\\\$x\\\\\\\\y\" --background"

    describe "input" $ do
      it "reports only what changed" $ do
        let held ks = B.pack ([1, 0, 15, 0] ++ [if k `elem` ks then 1 else 0 | k <- [0 .. 14 :: Int]])
            (a, e1) = step originalV2 (released originalV2) (held [2])
            (b, e2) = step originalV2 a (held [2, 7])
            (_, e3) = step originalV2 b (held [7])
        (e1, e2, e3) `shouldBe` ([KeyDown (Key 2)], [KeyDown (Key 7)], [KeyUp (Key 2)])
      it "un-mirrors the original's columns" $
        snd (step original (released original) (B.pack (1 : 1 : replicate 14 0))) `shouldBe` [KeyDown (Key 4)]
      it "reads dials and the touch strip" $ do
        let ev = snd . step plus (released plus) . B.pack . take 14 . (++ repeat 0)
        ev [1, 3, 5, 0, 1, 0, 0xfe, 3] `shouldBe` [DialTurn 1 (-2), DialTurn 2 3]
        ev [1, 3, 5, 0, 0, 0, 0, 0, 1] `shouldBe` [DialDown 3]
        ev [1, 2, 14, 0, 1, 0, 0x2c, 1, 50, 0] `shouldBe` [Touch 300 50 Tap]
      it "ignores short reports" $
        snd (step xl (released xl) (B.pack [1, 0, 1])) `shouldBe` []

    describe "pictures" $ do
      forM_ [("v2", originalV2), ("mini", mini), ("plus", plus)] $ \(name, spec) ->
        it ("turns them as the Python library does: " <> name) $ do
          from <- rgb "corner.png"
          to   <- rgb ("corner-" <> name <> ".png")
          same (orient spec from) to
      forM_ ["webp", "gif"] $ \kind ->
        it ("composites every frame of an animated " <> kind) $ do
          a <- decode 72 id <$> B.readFile (fixture ("moving." <> kind)) >>= (>>= either fail pure)
          map frameMillis (toList (frames a)) `shouldBe` [40, 80, 120, 200, 60]
          loops a `shouldBe` (if kind == "gif" then Forever else Times 3)
          forM_ (zip [0 :: Int ..] (toList (frames a))) $ \(i, f) -> do
            want <- readImage (fixture (printf "moving-%s-%d.png" kind i)) >>= either fail (pure . convertRGBA8)
            alphaSame (frameShown f) want
      it "treats a still WebP as one frame" $ do
        a <- decode 72 id <$> B.readFile (fixture "still.webp") >>= (>>= either fail pure)
        fmap (\f -> pixelAt (frameShown f) 3 3) (toList (frames a)) `shouldBe` [PixelRGBA8 200 100 50 128]
      it "reports damage instead of crashing" $ do
        b <- B.readFile (fixture "moving.webp")
        forM_ [B.take n b | n <- [0, 12, 40, B.length b - 20]] $ \cut ->
          (either (const True) (const False) <$> decode 72 imageWidth cut) `shouldReturn` True
      it "keeps proportions and blends alpha over the background" $ do
        let wide = generateImage (\_ _ -> PixelRGBA8 200 100 0 128) 200 100
            out  = fitSquare (PixelRGB8 0 0 0) 72 wide
        (pixelAt out 36 5, pixelAt out 36 36, pixelAt out 36 66)
          `shouldBe` (PixelRGB8 0 0 0, PixelRGB8 100 50 0, PixelRGB8 0 0 0)
      it "makes files of the size the original's firmware expects" $
        map (B.length . nativeBytes . frameShown) (toList (frames (solid original (PixelRGB8 1 2 3)))) `shouldBe` [15606]

      it "uses a font given as a file, and the default if it is missing" $ do
        found <- lines <$> readProcess "fc-list" [":lang=en:scalable=true", "file"] ""
        let files = [takeWhile (/= ':') f | f <- found, any (`Data.List.isInfixOf` f) [".ttf", ".otf"]]
            draw f = imageData <$> drawLabel 1 72 (Label "Wig" f 20 (PixelRGB8 255 255 255) Centred Middle)
        drawn <- mapM (draw . pack) (take 40 files)
        usual <- draw ""
        any (/= usual) drawn `shouldBe` not (null files)
        draw "/nowhere/lost.ttf" `shouldReturn` usual
      it "writes JPEGs with a JFIF header" $
        map (B.take 4 . nativeBytes . frameShown) (toList (frames (solid xl (PixelRGB8 1 2 3))))
          `shouldBe` [B.pack [0xff, 0xd8, 0xff, 0xe0]]

    describe "pictures kept on disk" $ do
      let black = PixelRGB8 0 0 0
          file = "dist-newstyle/cached.webp"
          of' colour n = Cache.source file colour n >>= maybe (fail "no source") pure
          draw n = drawLookAt 1 n plain { icon = Just file } >>= either fail pure
          fresh = do
            Cache.cacheFolder >>= removePathForcibly
            createDirectoryIfMissing True "dist-newstyle"
            copyFile (fixture "moving.webp") file
          nothing s = Cache.recall s >>= \x -> isNothing x `shouldBe` True
          only = Cache.cacheFolder >>= \f -> map (f </>) <$> listDirectory f
      it "come back as they were, for the same file, background and size" $ do
        fresh
        film <- draw 72
        s <- of' black 72
        nothing s
        Cache.keep s film
        back <- Cache.recall s
        (back == Just film) `shouldBe` True
        of' (PixelRGB8 1 2 3) 72 >>= nothing
        of' black 144 >>= nothing
        length <$> only `shouldReturn` 1
      it "are drawn again when the file has changed, replacing the old" $ do
        fresh
        let draw' = of' black 72 >>= \s -> draw 72 >>= Cache.keep s
        draw'
        copyFile (fixture "moving.gif") file
        of' black 72 >>= nothing
        draw'
        length <$> only `shouldReturn` 1
        -- Even by one of the same size and date.
        time <- getModificationTime file
        copyFile file (file <> ".new") >> setModificationTime (file <> ".new") time >> renameFile (file <> ".new") file
        of' black 72 >>= nothing
      it "are as good as not there when damaged" $ do
        fresh
        s <- of' black 72
        draw 72 >>= Cache.keep s
        [kept] <- only
        good <- B.readFile kept
        forM_ ([B.take n good | n <- [0, 3, 40, B.length good - 5]] <> [B.map (+ 1) good, B.take (B.length good - 60) good <> B.replicate 60 7]) $ \bad -> do
          B.writeFile kept bad
          nothing s
      it "are used by the gallery, which does without a place to keep them" $ do
        fresh
        let look' = plain { icon = Just file }
            once' = newGallery 1 72 (const pure) >>= (`art` look') >>= wait
        first' <- once'
        length <$> only `shouldReturn` 1
        again <- once'
        (again == first') `shouldBe` True
        folder <- Cache.cacheFolder
        removePathForcibly folder >> writeFile folder ""
        without <- once'
        (without == first') `shouldBe` True
        removePathForcibly folder
      it "are taken anew while running, also when a missing file turns up" $ do
        fresh
        g <- newGallery 1 72 (const pure)
        let look' = plain { icon = Just file }
            now = art g look' >>= wait
        old <- now
        renewed g `shouldReturn` S.empty
        copyFile (fixture "still.webp") file
        renewed g `shouldReturn` S.fromList [file]
        new <- now
        (length (frames old), length (frames new)) `shouldBe` (5, 1)
        removeFile file
        renewed g `shouldReturn` S.fromList [file]
        _ <- now
        renewed g `shouldReturn` S.empty
        copyFile (fixture "moving.webp") file
        renewed g `shouldReturn` S.fromList [file]
        back <- now
        (back == old) `shouldBe` True
      it "are thrown out when long unused" $ do
        fresh
        forM_ [72, 73, 74] $ \n -> of' black n >>= \s -> draw n >>= Cache.keep s
        old : _ <- only
        setModificationTime old (UTCTime (fromGregorian 2020 1 1) 0)
        Cache.tidy
        left <- only
        (length left, old `elem` left) `shouldBe` (2, False)

    describe "settings from streamdeck-ui" $ do
      let v2 = readSettings (fixture "settings-v2.json") >>= either fail (pure . (M.! "CL01A0") . layouts)
          face l p k n = faces (pages l M.! p M.! Key k) M.! n
      it "brings every page across, numbered as the old program does" $ do
        l <- v2
        (M.keys (pages l), firstPage l, brightnessLevel l, dimAfter l, dimTo l) `shouldBe` ([1, 2, 5], 1, 70, Just 1800, 10)
      it "reads what buttons do and show" $ do
        l <- v2
        actions (face l 1 0 1) `shouldBe` [Run "fish -c \"translate\""]
        actions (face l 1 1 1) `shouldBe` [GoTo 2]
        actions (face l 2 7 1) `shouldBe` [PressKeys "ctrl+c", TypeText "hello"]
        showing (pages l M.! 1 M.! Key 2) `shouldBe` 2
        label (look (face l 2 7 1)) `shouldBe` Just (Label "Größe\n100 %" "" 14 (PixelRGB8 255 255 255) AtRight Top)
        background (look (face l 1 2 1)) `shouldBe` PixelRGB8 0x80 0x20 0x20
      it "reads the older format" $ do
        Imported m <- readSettings (fixture "settings-v1.json") >>= either fail pure
        let l = m M.! "OLD1"
        (M.keys (pages l), firstPage l, dimAfter l) `shouldBe` ([1, 2], 2, Nothing)
        actions (face l 1 3 1) `shouldBe` [Run "true"]
      it "explains a file it cannot read" $ do
        parseSettings "/" "{\"streamdeck_ui_version\": 3, \"state\": {}}" `shouldSatisfy` either (const True) (const False)
        readSettings "/nowhere" >>= (`shouldSatisfy` either (const True) (const False))
      it "finds icons under ~" $ do
        Imported m <- either fail pure $ parseSettings "/home/me" "{\"streamdeck_ui_version\":1,\"state\":{\"A\":{\"buttons\":{\"0\":{\"0\":{\"icon\":\"~/x.png\"}}}}}}"
        icon (look (face (m M.! "A") 1 0 1)) `shouldBe` Just "/home/me/x.png"

      it "survive being written and read in PowerDeck's own format" $ do
        forM_ ["settings-v2.json", "settings-v1.json"] $ \f -> do
          s <- loadFrom (fixture f) >>= either fail pure
          decodeSettings (encodeSettings s) `shouldBe` Right s
        s <- fmap (renamed . open) <$> (loadFrom (fixture "settings-v2.json") >>= either fail pure)
        decodeSettings (encodeSettings (remembered <$> s)) `shouldBe` Right (remembered <$> s)
      it "are saved in one go, with the last ones kept" $ do
        let f = "dist-newstyle/kept/settings.json"
            one = M.singleton "A" blank
            two = M.singleton "A" blank { brightnessLevel = 5 }
        save f one >> save f two
        loadFrom f `shouldReturn` Right two
        loadFrom (f <> ".bak") `shouldReturn` Right one
      it "are not read if a newer version made them" $
        decodeSettings "{\"powerdeck\": 99, \"decks\": {}}" `shouldSatisfy` either (const True) (const False)

    describe "keeping streamdeck-ui's settings in step" $ do
      let redo l = rewrite "/home/me" M.empty (M.singleton "CL01A0" l)
          change k f l = layout (editFace (Key k) f (open l))
      it "leaves an unchanged file as it is, to the byte" $ do
        b <- B.readFile (fixture "settings-v2.json")
        Imported s <- either fail pure (parseSettings "/home/me" b)
        (rewrite "/home/me" M.empty s b == Right b) `shouldBe` True
      it "changes only what was changed" $ do
        b <- B.readFile (fixture "settings-v2.json")
        Imported s <- either fail pure (parseSettings "/home/me" b)
        new <- either fail pure (redo (change 1 (\f -> f { actions = [Run "café \"x\" 🎵", GoTo 5] }) (s M.! "CL01A0")) b)
        let different = [(o, n) | (o, n) <- zip (B.split 10 b) (B.split 10 new), o /= n]
        map snd different `shouldBe` [ "                                \"command\": \"caf\\u00e9 \\\"x\\\" \\ud83c\\udfb5\",", "                                \"switch_page\": 5," ]
        length (B.split 10 b) `shouldBe` length (B.split 10 new)
      it "writes what it can read back" $ do
        forM_ ["settings-v2.json", "settings-v1.json"] $ \f -> do
          b <- B.readFile (fixture f)
          Imported s <- either fail pure (parseSettings "/home/me" b)
          let edited = fmap (\l -> remembered ((swapButtons (Key 0) (Key 3) (addFace (Key 3) (addPage (open l)))) { level = 33 })) s
              used l = l { pages = M.filter (any ((/= emptyFace)) . faces) <$> pages l }
          new <- either fail pure (rewrite "/home/me" M.empty edited b)
          fmap (fmap used . layouts) (parseSettings "/home/me" new) `shouldBe` Right (used <$> edited)
      it "keeps ~ in paths, other decks, and things it does not know" $ do
        let b = "{\"streamdeck_ui_version\":2,\"more\":1,\"state\":{\"X\":{\"buttons\":{},\"page\":0},\"A\":{\"buttons\":{\"0\":{\"0\":{\"state\":0,\"states\":{\"0\":{\"icon\":\"~/i.png\",\"odd\":7}}}}},\"page\":0}}}"
        Imported s <- either fail pure (parseSettings "/home/me" b)
        new <- either fail pure (rewrite "/home/me" M.empty (M.singleton "A" (change 0 (\f -> f { actions = [Run "x"] }) (s M.! "A"))) b)
        forM_ ["~/i.png", "\"odd\": 7", "\"more\": 1", "\"X\"", "\"command\": \"x\""] $ \t -> (t :: ByteString, t `B.isInfixOf` new) `shouldBe` (t, True)
      it "names the file of a font" $ do
        Just f <- fontFile "Liberation Sans Bold"
        (".ttf" `isSuffixOf` f, "Bold" `isInfixOf` f) `shouldBe` (True, True)
      it "goes both ways, and keeps whatever it replaces" $ do
        dir <- makeAbsolute "dist-newstyle/mirror"     -- relative ones are not honoured
        let old = dir <> "/old.json"
            press' l = change 0 (\f -> f { actions = [Run l] })
        _ <- try (removeDirectoryRecursive dir) :: IO (Either IOException ())
        createDirectoryIfMissing True dir
        copyFile (fixture "settings-v2.json") old
        first <- B.readFile old
        setEnv "STREAMDECK_UI_CONFIG" old >> setEnv "XDG_STATE_HOME" dir
        ours <- loadFrom old >>= either fail pure
        let mine = M.adjust ((\l -> l { pageNames = M.singleton 2 "Music", pageApps = M.singleton 2 "firefox" }) . press' "mine") "CL01A0" ours
        catchUp mine `shouldReturn` Nothing
        reflect mine `shouldReturn` Nothing
        B.readFile (old <> ".before-powerdeck") `shouldReturn` first
        catchUp mine `shouldReturn` Nothing
        -- The old program changes another key while we are away.
        now <- B.readFile old
        Imported n <- either fail pure (parseSettings "/" now)
        let theirs = M.adjust (change 3 (\f -> f { actions = [Run "theirs"] })) "CL01A0" n
        either fail (B.writeFile old) (rewrite "/" M.empty theirs now)
        Just both <- catchUp mine
        let l = both M.! "CL01A0"
            runs k = actions (faceAt (Key k) (open l))
        (runs 0, runs 3, pageNames l, pageApps l) `shouldBe` ([Run "mine"], [Run "theirs"], M.singleton 2 "Music", M.singleton 2 "firefox")
        -- And while we are not.
        Just said <- reflect mine
        said `shouldContain` "conflict"
        B.readFile (old <> ".conflict") >>= (`shouldSatisfy` B.isInfixOf "theirs")
      it "does not make a file for those who never had one" $ do
        setEnv "STREAMDECK_UI_CONFIG" "dist-newstyle/mirror/none.json"
        reflect (M.singleton "A" blank) `shouldReturn` Nothing
        doesFileExist "dist-newstyle/mirror/none.json" `shouldReturn` False

    describe "editing" $ do
      let run c = editFace (Key 3) (\f -> f { actions = [Run c] })
          v0 = open blank
      it "starts a button where there was none, and swaps and clears it" $ do
        let v = swapButtons (Key 3) (Key 9) (run "a" v0)
        (actions (faceAt (Key 9) v), M.keys (current v)) `shouldBe` ([Run "a"], [Key 9])
        current (clearButton (Key 9) v) `shouldBe` M.empty
      it "copies all of a key to another page, over what was there" $ do
        let from = chooseFace (Key 3) 1 (run "b" (addFace (Key 3) (run "a" v0)))
            there = editFace (Key 5) (\f -> f { actions = [Run "old"] }) (addPage from)
        copied <- maybe (fail "nothing to copy") pure (buttonAt (Key 3) from)
        let v = putButton (Key 5) copied there
        (page v == page from, buttonAt (Key 5) v) `shouldBe` (False, Just copied)
        (M.size (faces copied), showing copied) `shouldBe` (2, 1)
        M.lookup (page from) (pages (layout v)) `shouldBe` M.lookup (page from) (pages (layout from))
        buttonAt (Key 7) v `shouldBe` Nothing
      it "adds, names and removes pages without renumbering" $ do
        let v = renamePage 2 "Music" (addPage (addPage v0))
            w = removePage 2 v { page = 2 }
        (page v, M.keys (pages (layout v)), pageTitle (layout v) 2, pageTitle (layout v) 3) `shouldBe` (3, [1, 2, 3], "Music", "Page 3")
        (page w, M.keys (pages (layout w)), pageNames (layout w)) `shouldBe` (1, [1, 3], M.empty)
        page (addPage w) `shouldBe` 2
        removePage 1 v0 `shouldBe` v0
      it "keeps faces apart" $ do
        let v = run "b" (addFace (Key 3) (run "a" v0))
        map actions (M.elems (faces (current v M.! Key 3))) `shouldBe` [[Run "a"], [Run "b"]]
        actions (faceAt (Key 3) (chooseFace (Key 3) 1 v)) `shouldBe` [Run "a"]
        actions (faceAt (Key 3) (removeFace (Key 3) v)) `shouldBe` [Run "a"]

    describe "pages of clients" $ do
      let page' says _ = M.singleton (Key 0) (Button 1 (M.fromList [(1, says 2), (2, says 1)]))
          two n = [("a", "A", page' (\s -> Face plain [ShowFace s, Tell "c" n])), ("b", "B", \number -> M.singleton (Key 1) (Button 1 (M.singleton 1 (Face plain [GoTo m | Just m <- [number "a"]]))))]
          v0 = open blank
          placed = placeClient "c" "1" (two "x") v0
          here v = v { around = S.singleton "c" }
      it "come after yours, and are not replaced while they are the same" $ do
        M.keys (pages (layout placed)) `shouldBe` [1, 2, 3]
        (page placed, homePage (layout placed), placedAs "c" "1" (layout placed), placedAs "c" "2" (layout placed)) `shouldBe` (1, Just 1, True, False)
        let mine = renamePage 2 "Mine" placed
        placeClient "c" "1" (two "x") mine `shouldBe` mine
        placedAs "c" "1" (layout (removePage 3 placed)) `shouldBe` False
      it "keep their numbers when they change, and go when they are no longer sent" $ do
        let v = placeClient "c" "2" (reverse (drop 1 (two "y"))) placed { page = 2 }
        (M.keys (pages (layout v)), page v, pageTitle (layout v) 3) `shouldBe` ([1, 3], 1, "B")
        M.keys (pages (layout (placeClient "d" "1" (two "z") placed))) `shouldBe` [1 .. 5]
      it "do nothing and are grey while it is away, but still lead elsewhere" $ do
        let v = placed { page = 2 }
        (tells (Key 0) v, press (Key 0) v) `shouldBe` ([], (v, []))
        tells (Key 0) (here v) `shouldBe` [("c", "x")]
        showing (current (fst (press (Key 0) (here v))) M.! Key 0) `shouldBe` 2
        page (fst (press (Key 1) placed { page = 3 })) `shouldBe` 2
        map (map faded . M.elems) [looksOn 2 v, looksOn 3 v, looksOn 2 (here v)] `shouldBe` [[True], [False], [False]]
      it "still reach it from a copy on another page" $ do
        let v = putButton (Key 5) (current placed { page = 2 } M.! Key 0) placed
        (tells (Key 5) (here v), fmap faded (looksOn 1 v)) `shouldBe` ([("c", "x")], M.singleton (Key 5) True)
      it "are kept in the settings, but not in streamdeck-ui's" $ do
        let s = M.singleton "A" (layout placed)
        decodeSettings (encodeSettings s) `shouldBe` Right s
        withoutClients (layout placed) { firstPage = 3 } `shouldBe` blank
      it "come along to a new deck in place of the only one, but the two do not share them" $ do
        station <- newStation (M.singleton "A" (layout placed))
        (serial, v) <- atomically (welcome "B" xl station)
        (serial, layout <$> Just (open (layout placed))) `shouldBe` ("B", Just (layout placed))
        layout <$> readTVarIO v `shouldReturn` layout placed
        atomically (modifyTVar' v (\w -> w { page = 2 }))
        (_, a) <- atomically (welcome "A" originalV2 station)
        page <$> readTVarIO a `shouldReturn` 1
        -- A third one, with both of them there, starts afresh.
        (_, c) <- atomically (welcome "C" mini station)
        layout <$> readTVarIO c `shouldReturn` blank
        M.keys <$> readTVarIO (views station) `shouldReturn` ["A", "B", "C"]
        M.map keyCount <$> readTVarIO (attached station) `shouldReturn` M.fromList [("A", 15), ("B", 32), ("C", 6)]
      it "survive undoing a change from before they came" $ do
        let edited = editFace (Key 7) (\f -> f { actions = [Run "a"] }) v0
            back = restore blank 1 (placeClient "c" "1" (two "x") edited)
        layout back `shouldBe` layout placed
        -- One of yours that has gone, and whose number it took, is worth more.
        let lost = blank { pages = M.fromList [(1, M.empty), (2, M.singleton (Key 3) (Button 1 (M.singleton 1 (Face plain [Run "b"]))))] }
        M.lookup 2 (pages (layout (restore lost 2 placed))) `shouldBe` M.lookup 2 (pages lost)
      it "are drawn in grey, and stand still" $ do
        Right a <- drawLook 72 plain { icon = Just (fixture "moving.webp"), faded = True }
        let i = frameShown (NE.head (frames a))
        (length (frames a), and [r == g && g == b | x <- [0, 9 .. 71], y <- [0, 9 .. 71], PixelRGB8 r g b <- [pixelAt i x y]]) `shouldBe` (1, True)

    describe "commands split as Python's shlex does" $
      forM_ commands $ \line -> do
        let (c, want) = maybe (error line) id (decodeStrict (encodeUtf8 (pack line))) :: (String, Maybe [String])
        it (show c) $ either (const Nothing) Just (splitCommand c) `shouldBe` want

    it "commands leave the sandbox when there is one" $ do
      (forHost True ["fish", "-c", "a b"], forHost False ["x"]) `shouldBe` (["flatpak-spawn", "--host", "fish", "-c", "a b"], ["x"])

    describe "pressing keys" $ do
      it "changes page and face, and remembers the face" $ do
        l <- fst . (\v -> (v, ())) <$> (readSettings (fixture "settings-v2.json") >>= either fail (pure . (M.! "CL01A0") . layouts))
        let v0 = open l
            (v1, _) = press (Key 2) v0
            (v2', _) = press (Key 1) v1
            (v3, e3) = press (Key 8) v2'
            (v4, _) = press (Key 0) v3
        showing (current v1 M.! Key 2) `shouldBe` 1
        (page v2', page v3, e3) `shouldBe` (2, 2, [Missing (GoTo 9)])
        (page v4, showing (current v4 M.! Key 2)) `shouldBe` (1, 1)
        level (fst (press (Key 3) v0)) `shouldBe` 80
      it "goes round all the pages" $ do
        l <- readSettings (fixture "settings-v2.json") >>= either fail (pure . (M.! "CL01A0") . layouts)
        map page (take 4 (iterate nextPage (open l))) `shouldBe` [1, 2, 5, 1]

    describe "keystrokes" $ do
      let tap = map (\k -> [K.Tap k])
      it "are read as streamdeck-ui reads them" $ do
        K.parseKeys "ctrl+c" `shouldBe` Right [[K.Hold K.Ctrl, K.Tap "c"]]
        K.parseKeys "Ctrl + K, ctrl+plus,comma" `shouldBe`
          Right [[K.Hold K.Ctrl, K.Tap "k"], [K.Hold K.Ctrl, K.Tap "plus"], [K.Tap "comma"]]
        K.parseKeys "enter,esc,pageup,f12,numpad_3,media_play_pause,/,\228" `shouldBe`
          Right (tap ["Return", "Escape", "Prior", "F12", "KP_3", "XF86AudioPlay", "slash", "U00E4"])
        K.parseKeys "a,delay,delay 2.5,delay.1,b" `shouldBe`
          Right [[K.Tap "a"], [K.Pause 500], [K.Pause 2500], [K.Pause 100], [K.Tap "b"]]
        K.parseKeys " , " `shouldBe` Right []
      it "mean with Shift what a keyboard makes of it" $ do
        K.parseKeys "shift+h,ctrl+shift+1,shift+!,shift+left" `shouldBe`
          Right [ [K.Hold K.Shift, K.Tap "H"], [K.Hold K.Ctrl, K.Hold K.Shift, K.Tap "exclam"]
                , [K.Hold K.Shift, K.Tap "exclam"], [K.Hold K.Shift, K.Tap "Left"] ]
      it "say which key does not exist" $ do
        K.parseKeys "ctrl+foo" `shouldBe` Left "there is no key called foo"
        K.parseKeys "delay-1" `shouldBe` Left "-1 is not a number of seconds"
        K.parseKeys "-x" `shouldBe` Left "there is no key called -x"
      it "are recorded once each, however long they are held" $ do
        let play = snd . Data.List.mapAccumL (flip (K.record K.ByName)) K.idle
            down n k c = K.Pressed n k c
            up = K.Released
            got ts = [t | Just t <- play ts]
        got [ down 37 "Control_L" Nothing [], down 50 "Shift_L" Nothing [K.Ctrl]
            , down 28 "T" (Just 'T') [K.Ctrl, K.Shift], down 28 "T" (Just 'T') [K.Ctrl, K.Shift]
            , up 28, up 50, up 37, down 43 "h" (Just 'h') [], up 43 ] `shouldBe` ["ctrl+shift+t", "h"]
        got [down 133 "Super_L" Nothing [], up 133] `shouldBe` ["super"]
        got [down 10 "exclam" (Just '!') [K.Shift], down 23 "ISO_Left_Tab" Nothing [K.Shift]] `shouldBe` ["shift+!", "shift+tab"]
        got [down 1 "comma" (Just ',') [], down 2 "plus" (Just '+') [], down 3 "space" (Just ' ') [], down 4 "Return" (Just '\r') []]
          `shouldBe` ["comma", "plus", "space", "enter"]
        got [down 24 "at" (Just '@') [K.AltGr], down 81 "KP_9" (Just '9') []] `shouldBe` ["@", "kp9"]
      it "are recorded by their place, if you like, and sent that way" $ do
        let got ts = [t | Just t <- snd (Data.List.mapAccumL (flip (K.record K.ByPlace)) K.idle ts)]
        got [ K.Pressed 24 "at" (Just '@') [K.AltGr], K.Released 24, K.Pressed 29 "z" (Just 'z') [], K.Released 29
            , K.Pressed 9 "Escape" Nothing [], K.Released 9, K.Pressed 105 "Control_R" Nothing [], K.Released 105, K.Pressed 191 "F13" Nothing [K.Ctrl] ]
          `shouldBe` ["alt_gr+key_q", "key_y", "key_esc", "key_rightctrl", "ctrl+key_code183"]
        K.parseKeys "shift+key_1,key_102nd,key_code183" `shouldBe` Right [[K.Hold K.Shift, K.Exactly 2], [K.Exactly 86], [K.Exactly 183]]
        K.parseKeys "key_foo" `shouldBe` Left "there is no key called key_foo"
        K.parseKeys "key_code999" `shouldBe` Left "there is no key called key_code999"
        K.commands K.Xdotool (K.Keys "key_esc") `shouldBe` Right [(["keydown", "009", "sleep", "0.030", "keyup", "009", "sleep", "0.020"], "")]
        K.commands K.Wtype (K.Keys "key_esc") `shouldSatisfy` either (const True) (const False)
      it "can all be sent once recorded" $
        forM_ (map (: []) ['!' .. '~'] ++ ["\228", "\1078"]) $ \c ->
          K.parseKeys (K.keyName "some_key" (Just (head c))) `shouldSatisfy` either (const False) ((== 1) . length)
      it "are held and let go in order, and text stays off the command line" $ do
        K.commands K.Wtype (K.Keys "ctrl+c") `shouldBe`
          Right [(["-M", "ctrl", "-P", "c", "-s", "30", "-p", "c", "-m", "ctrl", "-s", "20"], "")]
        K.commands K.Xdotool (K.Keys "ctrl+c") `shouldBe`
          Right [(["keydown", "Control_L", "keydown", "c", "sleep", "0.030", "keyup", "c", "keyup", "Control_L", "sleep", "0.020"], "")]
        K.commands K.Wtype (K.Keys "super") `shouldBe` Right [(["-P", "Super_L", "-s", "30", "-p", "Super_L", "-s", "20"], "")]
        forM_ [K.Wtype, K.Xdotool] $ \t -> case K.commands t (K.Words "secret") of
          Right [(args, input)] -> ("secret" `elem` args, input) `shouldBe` (False, "secret")
          other -> expectationFailure (show other)

      it "include the keys only some keyboards have" $ do
        K.parseKeys "calc,mail,undo,screenlock,zoomin" `shouldBe`
          Right (tap ["XF86Calculator", "XF86Mail", "Undo", "XF86ScreenSaver", "XF86ZoomIn"])
        K.parseKeys "102nd,shift+102nd,shift+<" `shouldBe`
          Right [[K.Tap "less"], [K.Hold K.Shift, K.Tap "greater"], [K.Hold K.Shift, K.Tap "less"]]
        K.keyName "XF86Calculator" Nothing `shouldBe` "calc"

    describe "taking over pages" $ do
      let named n = (blank :: Layout) { pageNames = M.singleton 1 n }
          names st = atomically (readTVar (views st) >>= traverse (fmap (M.lookup 1 . pageNames . layout) . readTVar))
          try' here old new = do
            st <- newStation (M.fromList old)
            changed <- atomically (takeIn here (M.fromList new) st)
            (,) changed . M.toList <$> names st
      it "gives each deck its own, and leaves other decks alone" $
        try' "A" [("A", named "a"), ("B", named "b")] [("B", named "new"), ("C", named "c")]
          `shouldReturn` (["B", "C"], [("A", Just "a"), ("B", Just "new"), ("C", Just "c")])
      it "gives those of another deck to the one on show" $
        try' "A" [("A", named "a"), ("B", named "b")] [("Z", named "z")] `shouldReturn` (["A"], [("A", Just "z"), ("B", Just "b")])
      it "works before any deck was ever connected" $
        try' "" [] [("Z", named "z")] `shouldReturn` (["Z"], [("Z", Just "z")])
      it "is seen by those who had the old ones" $ do
        st <- newStation (M.singleton "A" (named "a"))
        v <- (M.! "A") <$> readTVarIO (views st)
        _ <- atomically (takeIn "A" (M.singleton "A" (named "new")) st)
        M.lookup 1 . pageNames . layout <$> readTVarIO v `shouldReturn` Just "new"
      it "can be added to those there are" $ do
        let going = Face plain [GoTo 3, GoTo 2, GoTo 9, Run "x"]
            kit = blank { pages = M.fromList [(1, M.empty), (2, M.singleton (Key 0) (Button 1 (M.singleton 1 going))), (3, M.singleton (Key 1) (Button 1 (M.singleton 1 going))), (5, M.singleton (Key 2) (Button 1 (M.singleton 1 emptyFace)))]
                        , pageNames = M.fromList [(1, "empty"), (2, "Music"), (3, "music (2)"), (5, "Mail")]
                        , pageApps = M.fromList [(2, "steam_app_620"), (3, "org.mozilla.firefox"), (5, "kitty")] }
            mine = blank { pages = M.fromList [(1, M.empty), (4, M.empty)], pageNames = M.fromList [(1, "MUSIC"), (4, "Kitty")], pageApps = M.singleton 1 "firefox", brightnessLevel = 33 }
            (v, kept) = addPages kit (open mine)
            l = layout v
        M.keys (pages l) `shouldBe` [1, 4, 5, 6, 7]
        pageNames l `shouldBe` M.fromList [(1, "MUSIC"), (4, "Kitty"), (5, "Music (2)"), (6, "music (2) (2)"), (7, "Mail")]
        (pageApps l, kept) `shouldBe` (M.fromList [(1, "firefox"), (5, "steam_app_620")], ["org.mozilla.firefox", "kitty"])
        (page v, brightnessLevel l) `shouldBe` (5, 33)
        -- Page 9 was missing there, and must not become one of ours.
        [actions f | p <- M.elems (pages l), b <- M.elems p, f <- M.elems (faces b)] `shouldBe` [[GoTo 6, GoTo 5, Run "x"], [GoTo 6, GoTo 5, Run "x"], []]
        fst (addPages blank (open mine)) `shouldBe` open mine
      it "still lead where they did, whichever pages are removed afterwards" $ do
        -- Each page says which it is, and has a key to every page of its file.
        let file name ns = blank { pages = M.fromList [(n, M.fromList (zip (map Key [0 ..])
                (says (Run (name <> T.pack (show n))) : [says (GoTo m) | m <- ns]))) | n <- ns] }
            says a = Button 1 (M.singleton 1 (Face plain [a]))
            which v n = listToMaybe [t | Just p <- [M.lookup n (pages (layout v))], Just b <- [M.lookup (Key 0) p], f <- M.elems (faces b), Run t <- actions f]
            -- Where the keys of every page lead now, by what is there.
            links v = M.fromList [(t, [which v to | b <- M.elems p, f <- M.elems (faces b), GoTo to <- actions f])
                                 | (n, p) <- M.toList (pages (layout v)), Just t <- [which v n]]
            both = fst (addPages (file "new" [1 .. 5]) (open (file "old" [1 .. 3])))
            whole = links both
        M.keys whole `shouldBe` ["new1", "new2", "new3", "new4", "new5", "old1", "old2", "old3"]
        whole M.! "new2" `shouldBe` map Just ["new1", "new2", "new3", "new4", "new5"]
        whole M.! "old3" `shouldBe` map Just ["old1", "old2", "old3"]
        forM_ (init (Data.List.subsequences (M.keys (pages (layout both))))) $ \gone -> do
          let v = foldr removePage both gone
              left = M.keys (links v)
              expected = M.map (map (>>= \t -> if t `elem` left then Just t else Nothing)) (M.restrictKeys whole (S.fromList left))
              leadsAsBefore w = M.restrictKeys (links w) (S.fromList left) `shouldBe` expected
          length left `shouldBe` 8 - length gone
          leadsAsBefore v
          -- Nor do pages that come later end up under a number that a key still leads to.
          let later = addPage (fst (addPages (file "more" [1, 2]) (addPage v)))
          M.size (pages (layout later)) `shouldBe` 8 - length gone + 4
          leadsAsBefore later
          links later M.! "more2" `shouldBe` [Just "more1", Just "more2"]
          fmap (M.map (links . open)) (decodeSettings (encodeSettings (M.singleton "A" (layout later)))) `shouldBe` Right (M.singleton "A" (links later))
      it "are added to the decks they are for, or else to the one on show" $ do
        let full t = (named t) { pages = M.singleton 1 (M.singleton (Key 0) (Button 1 (M.singleton 1 emptyFace))) }
            add here old new = do
              st <- newStation (M.fromList old)
              (changed, _) <- atomically (addIn here (M.fromList new) st)
              (,) changed . M.toList <$> atomically (readTVar (views st) >>= traverse (fmap (M.elems . pageNames . layout) . readTVar))
            two = [("A", full "a"), ("B", full "b")]
        add "A" two [("B", full "new"), ("C", full "c")] `shouldReturn` (["B", "C"], [("A", ["a"]), ("B", ["b", "new"]), ("C", ["c"])])
        add "A" two [("X", full "x"), ("Y", full "y")] `shouldReturn` (["A"], [("A", ["a", "x", "y"]), ("B", ["b"])])
        add "" [] [("X", full "x")] `shouldReturn` (["X"], [("X", ["x"])])
        add "A" two [("X", blank)] `shouldReturn` ([], [("A", ["a"]), ("B", ["b"])])
      it "dims only decks that are there" $ do
        st <- newStation (M.fromList [("A", blank), ("B", blank)])
        let rests = atomically (readTVar (views st) >>= traverse (fmap rest . readTVar))
        atomically (resting st) `shouldReturn` Nothing
        atomically (writeTVar (attached st) (M.singleton "A" originalV2) >> dimOrWake st)
        M.elems <$> rests `shouldReturn` [Asleep, Awake]
        atomically (resting st) `shouldReturn` Just True
        atomically (dimOrWake st)
        M.elems <$> rests `shouldReturn` [Awake, Awake]

      it "can be exported one at a time, with nothing of the others" $ do
        let key as i = Button 1 (M.singleton 1 (Face plain { icon = Just i } as))
            l = blank { pages = M.fromList [(1, M.singleton (Key 0) (key [Run "secret"] "/a.png")), (4, M.fromList [(Key 0, key [PressKeys "q", GoTo 1] "/b.png"), (Key 1, key [GoTo 4] "/b.png"), (Key 2, key [GoTo 9, GoTo 1] "/b.png")])]
                      , pageNames = M.fromList [(1, "Private"), (4, "Portal 2")], pageApps = M.fromList [(1, "firefox"), (4, "steam_app_620")] }
            (one, led) = onlyPage 4 l
            as' s = [actions f | x <- M.elems s, p <- M.elems (pages x), b <- M.elems p, f <- M.elems (faces b)]
        (M.keys one, led, as' one) `shouldBe` (["shared"], 2, [[PressKeys "q"], [GoTo 4], []])
        any (`B.isInfixOf` encodeSettings one) ["secret", "Private", "firefox", "a.png"] `shouldBe` False
        -- And goes with the pages someone else has, on whichever deck they have.
        st <- newStation (M.singleton "THEIRS" l)
        atomically (addIn "THEIRS" one st) `shouldReturn` (["THEIRS"], ["steam_app_620"])
        got <- atomically (settingsNow st)
        fmap (M.map length . pages) got `shouldBe` M.singleton "THEIRS" (M.fromList [(1, 1), (4, 3), (5, 3)])
        [n | GoTo n <- concat (as' got)] `shouldBe` [1, 4, 9, 1, 5]

    describe "zip files" $ do
      let content z = [(n, c) | (n, _, c) <- z]
          some = [("pages.json", True, B.concat (replicate 500 "hello ")), ("icons/\228 \1078.png", False, B.pack [0 .. 255]), ("empty", True, "")]
      it "come back as they were" $
        fmap content (unzipped (BL.toStrict (zipped some))) `shouldBe` Right [(n, Right b) | (n, _, b) <- some]
      it "can be read by others, and theirs by us" $ do
        createDirectoryIfMissing True "dist-newstyle"
        BL.writeFile "dist-newstyle/ours.zip" (zipped some)
        said <- readProcess "python3" ["-c", "import zipfile; z = zipfile.ZipFile('dist-newstyle/ours.zip'); assert z.testzip() is None; print([(ascii(i.filename), i.file_size) for i in z.infolist()]); w = zipfile.ZipFile('dist-newstyle/theirs.zip', 'w', zipfile.ZIP_DEFLATED); w.writestr('a/b.txt', 'x' * 9999); w.comment = b'PK' * 40; w.close()"] ""
        said `shouldBe` "[(\"'pages.json'\", 3000), (\"'icons/\\\\xe4 \\\\u0436.png'\", 256), (\"'empty'\", 0)]\n"
        fmap content . unzipped <$> B.readFile "dist-newstyle/theirs.zip" `shouldReturn` Right [("a/b.txt", Right (BC.replicate 9999 'x'))]
      it "do not crash when damaged, or unpack more than they say" $ do
        let good = BL.toStrict (zipped some)
            bad b = either (const True) (any (\(_, _, c) -> either (const True) (const False) c)) (unzipped b)
            forced b = either length (sum . map (\(_, _, c) -> either length B.length c)) (unzipped b)
        forM_ [0, 7 .. B.length good - 1] $ \n -> do
          bad (B.take n good) `shouldBe` True
          _ <- evaluate (forced (B.take n good <> B.map complement8 (B.take 1 (B.drop n good)) <> B.drop (n + 1) good))
          pure ()
        -- 100 MB of nothing that says it is 10 bytes.
        let bomb = BL.toStrict (zipped [("x", True, B.replicate 100000000 0)])
            lie = B.pack [0x0a, 0, 0, 0]
            central = B.length bomb - 22 - 47
            small = B.take (central + 24) bomb <> lie <> B.drop (central + 28) bomb
        fmap content (unzipped small) `shouldBe` Right [("x", Left "it is larger than it says")]

    describe "pages with their pictures" $ do
      let there = "dist-newstyle/bundle"
          face' as i = Face plain { icon = i } as
          withIcons is = blank { pages = M.fromList [(1, M.fromList [(Key k, Button 1 (M.singleton 1 (face' [] (Just i)))) | (k, i) <- zip [0 ..] is])] }
          iconsOf s = [i | l <- M.elems s, p' <- M.elems (pages l), b <- M.elems p', f <- M.elems (faces b), Just i <- [icon (look f)]]
          clean = removePathForcibly there >> createDirectoryIfMissing True (there </> "a") >> createDirectoryIfMissing True (there </> "b")
      it "go into one file and come out elsewhere, looking the same" $ do
        clean
        copyFile (fixture "moving.webp") (there </> "a/x.webp") >> copyFile (fixture "moving.gif") (there </> "b/X.webp") >> copyFile (fixture "star.svg") (there </> "b/s.svg")
        let s = M.singleton "A" (withIcons [there </> "a/x.webp", there </> "b/X.webp", there </> "b/s.svg", there </> "a/x.webp", "/gone.png"])
        (zip', lost) <- bundled s
        lost `shouldBe` ["/gone.png"]
        BL.writeFile (there </> "p.zip") zip'
        Right b <- openPages (there </> "p.zip")
        M.keys (bundlePictures b) `shouldBe` ["icons/X-2.webp", "icons/s.svg", "icons/x.webp"]
        new <- unpackPictures (there </> "out") "p" b
        let is = iconsOf new
        map takeFileName is `shouldBe` ["x.webp", "X-2.webp", "s.svg", "x.webp", "gone.png"]
        forM_ (zip is ["a/x.webp", "b/X.webp", "b/s.svg", "a/x.webp"]) $ \(i, was) -> (==) <$> B.readFile i <*> B.readFile (there </> was) `shouldReturn` True
        -- Again is the same place, but other pictures of that name get their own.
        (iconsOf <$> unpackPictures (there </> "out") "p" b) `shouldReturn` is
        others <- iconsOf <$> unpackPictures (there </> "out") "p" b { bundlePictures = M.map (<> "!") (bundlePictures b) }
        take 1 others `shouldBe` [there </> "out/p-2/x.webp"]
        B.readFile (head is) `shouldNotReturn` ""
      it "cannot put anything anywhere else" $ do
        clean
        let evil = ["../../evil.png", "/tmp/powerdeck-evil.png", "icons/../../evil2.png", "icons/..\\evil3.png"]
            s = M.singleton "A" (withIcons evil)
        BL.writeFile (there </> "p.zip") (zipped (("pages.json", True, encodeSettings s) : [(e, False, "x") | e <- evil]))
        Right b <- openPages (there </> "p.zip")
        new <- unpackPictures (there </> "out") "../.." b
        out <- canonicalizePath (there </> "out")
        forM_ (iconsOf new) $ \i -> do
          real <- canonicalizePath i
          (out <> "/") `Data.List.isPrefixOf` real `shouldBe` True
          readFile i `shouldReturn` "x"
        doesFileExist "/tmp/powerdeck-evil.png" `shouldReturn` False
      it "take nothing that is not a picture, and nothing without pages" $ do
        clean
        let s = M.singleton "A" (withIcons ["icons/run.sh"])
        BL.writeFile (there </> "p.zip") (zipped [("pages.json", True, encodeSettings s), ("icons/run.sh", False, "x")])
        openPages (there </> "p.zip") `shouldReturn` Left "p.zip: icons/run.sh is not a picture"
        BL.writeFile (there </> "p.zip") (zipped [("readme", False, "x")])
        openPages (there </> "p.zip") `shouldReturn` Left "p.zip: there are no pages in it"
      it "may have been packed again by hand, or be plain settings" $ do
        clean
        let s = M.singleton "A" (withIcons ["icons/a.png"])
        BL.writeFile (there </> "p.zip") (zipped [("mine/pages.json", True, encodeSettings s), ("mine/icons/a.png", False, "x")])
        openPages (there </> "p.zip") `shouldReturn` Right (Bundle s (M.singleton "icons/a.png" "x"))
        Right old <- openPages (fixture "settings-v2.json")
        (M.keys (bundlePages old), bundlePictures old) `shouldBe` (["CL01A0"], M.empty)
      it "say all that they do, also in states not on show" $ do
        let l = blank { pages = M.singleton 1 (M.singleton (Key 2) (Button 1 (M.fromList
                  [(1, face' [Brighten 5, GoTo 1] Nothing), (2, face' [Run "rm -rf ~", PressKeys "enter", TypeText "hi"] Nothing)]))) }
        [(doingKey d, doingState d, doingWhat d) | d <- doings (M.singleton "A" l)]
          `shouldBe` [(3, Just 2, Run "rm -rf ~"), (3, Just 2, PressKeys "enter"), (3, Just 2, TypeText "hi")]
      it "cannot hide what they do" $ do
        plainly "echo hi\nrm\tx" `shouldBe` "echo hi\9166rm\8677x"
        plainly "a\8238b\8203c\160d\27[2J" `shouldBe` "a\\u{202e}b\\u{200b}c\\u{a0}d\\u{1b}[2J"
        plainly "Gr\252\223e \1078 \128512" `shouldBe` "Gr\252\223e \1078 \128512"
      it "cannot have a device read as a picture" $
        timeout 5000000 (drawLookAt 1 72 plain { icon = Just "/dev/zero" }) >>= \r -> case r of
          Just (Left why) -> why `shouldBe` "/dev/zero is not a file"
          _ -> expectationFailure "it was read"

    describe "pages for applications" $ do
      let v0 = renamePage 3 "Kate" (addPage (addPage (open blank))) `at` 1
          at v n = v { page = n }
          v1 = givePage 2 (Just "firefox") v0
      it "come forward with them, or by their name" $ do
        map (\a -> page (forApplication a v1)) ["Firefox", "org.mozilla.firefox", "org.kde.kate", "kitty", ""] `shouldBe` [2, 2, 3, 1, 1]
        page (forApplication "kitty" (v1 `at` 3)) `shouldBe` 3
      it "go again with them, back to the page before" $ do
        let run = map page . drop 1 . scanl (flip forApplication) v1
            turned = (forApplication "firefox" v1) { page = 3 }
        run ["firefox", "kitty"] `shouldBe` [2, 1]
        run ["firefox", ""] `shouldBe` [2, 1]
        -- From one to the other, then to neither: the page before both.
        run ["firefox", "kate", "kitty", "kate", ""] `shouldBe` [2, 3, 1, 3, 1]
        -- A page someone has turned to stays, and is the one to go back to.
        page (forApplication "kitty" turned) `shouldBe` 3
        map page (scanl (flip forApplication) (turned { page = 1 }) ["firefox", ""]) `shouldBe` [1, 2, 1]
        -- What is saved is the page before, not the one that came forward.
        firstPage (remembered (forApplication "firefox" v1)) `shouldBe` 1
      it "come forward for games by number or by name, and are called after them" $ do
        let numbered = givePage 2 (Just "steam_app_620") (renamePage 2 "steam_app_620" v0)
            called = nameAfter (M.singleton "steam_app_620" "Portal 2")
        map (\as -> page (forApplicationCalled as (renamePage 3 "Portal 2" v0))) [["steam_app_620", "Portal 2"], ["steam_app_620"], [""]] `shouldBe` [3, 1, 1]
        pageNames (layout (called numbered)) `shouldBe` M.fromList [(2, "Portal 2"), (3, "Kate")]
        pageApps (layout (called numbered)) `shouldBe` M.singleton 2 "steam_app_620"
        called (renamePage 2 "Mine" numbered) `shouldBe` renamePage 2 "Mine" numbered
      it "know what Steam's games are called" $ do
        map steamGame ["steam_app_2694490", "Steam_App_620", "steam_app_", "steam_app_../x", "steam", "firefox"]
          `shouldBe` [Just "2694490", Just "620", Nothing, Nothing, Nothing, Nothing]
        home <- (</> "dist-newstyle/steam-home") <$> getCurrentDirectory
        let steam = home </> ".local/share/Steam/steamapps"
            disk = home </> "other \"disk\""
        createDirectoryIfMissing True steam >> createDirectoryIfMissing True (disk </> "steamapps")
        writeFile (steam </> "libraryfolders.vdf") ("\"libraryfolders\"\n{\n\t\"1\"\n\t{\n\t\t\"path\"\t\t" <> show disk <> "\n\t}\n}\n")
        B.writeFile (steam </> "appmanifest_620.acf") "\"AppState\"\n{\n\t\"appid\"\t\t\"620\"\n\t\"name\"\t\t\"Portal 2\"\n\t\"installdir\"\t\t\"Portal 2\"\n}\n"
        B.writeFile (disk </> "steamapps/appmanifest_7.acf") "\"AppState\"\n{\n\t\"name\"\t\t\"Caf\195\169 \\\"X\\\"\"\n}\n"
        bracket (lookupEnv "HOME" <* setEnv "HOME" home) (maybe (unsetEnv "HOME") (setEnv "HOME")) $ \_ ->
          gamesNamed ["steam_app_620", "steam_app_7", "steam_app_8", "kitty"]
            `shouldReturn` M.fromList [("steam_app_620", "Portal 2"), ("steam_app_7", "Caf\233 \"X\"")]
      it "are one for each application" $ do
        pageApps (layout (givePage 1 (Just "Firefox") v1)) `shouldBe` M.fromList [(1, "Firefox")]
        pageApps (layout (givePage 2 Nothing v1)) `shouldBe` M.empty
        pageApps (layout (removePage 2 v1)) `shouldBe` M.empty
      it "are kept in the settings" $
        decodeSettings (encodeSettings (M.singleton "A" (layout v1))) `shouldBe` Right (M.singleton "A" (layout v1))
      it "follow what each desktop says" $ do
        map hyprlandEvent ["activewindow>>firefox,A, title", "activewindow>>,", "activewindowv2>>55", "workspace>>2"]
          `shouldBe` [Just "firefox", Just "", Nothing, Nothing]
        swayEvent "{\"change\":\"focus\",\"container\":{\"app_id\":\"foot\"}}" `shouldBe` Just "foot"
        swayEvent "{\"change\":\"focus\",\"container\":{\"app_id\":null,\"window_properties\":{\"class\":\"XTerm\"}}}" `shouldBe` Just "XTerm"
        swayEvent "{\"change\":\"title\",\"container\":{\"app_id\":\"foot\"}}" `shouldBe` Nothing
        x11Class "WM_CLASS(STRING) = \"xterm\", \"XTerm\"\n" `shouldBe` Just "XTerm"
        x11Class "WM_CLASS:  not found.\n" `shouldBe` Nothing
      it "can be chosen for any window there is, on any workspace" $ do
        hyprlandClients "[{\"class\":\"kitty\",\"workspace\":{\"id\":1}},{\"class\":\"\"},{\"title\":\"x\"},{\"class\":\"brave-browser\",\"workspace\":{\"id\":7}}]"
          `shouldBe` ["kitty", "", "brave-browser"]
        hyprlandClients "unknown request" `shouldBe` []
        fmap swayApps (decodeStrict "{\"nodes\":[{\"nodes\":[{\"app_id\":\"foot\",\"nodes\":[]}]},{\"floating_nodes\":[{\"app_id\":null,\"window_properties\":{\"class\":\"XTerm\"}}]}]}")
          `shouldBe` Just ["foot", "XTerm"]
      it "listen to Hyprland's sockets" $ do
        folder <- (</> "powerdeck-hypr") <$> getTemporaryDirectory
        createDirectoryIfMissing True folder
        let serving name act = do
              let path = folder </> name
              removePathForcibly path
              s <- N.socket N.AF_UNIX N.Stream N.defaultProtocol
              N.bind s (N.SockAddrUnix path) >> N.listen s 1
              forkIO (N.accept s >>= \(c, _) -> N.socketToHandle c ReadWriteMode >>= act)
        heard <- newTChanIO
        _ <- serving ".socket.sock" $ \h -> do
          asked <- B.hGet h 14
          when (asked == "j/activewindow") $ B.hPut h "{\"class\": \"kitty\", \"title\": \"x\"}"
          hClose h
        _ <- serving ".socket2.sock" $ \h ->
          B.hPut h "workspace>>2\nactivewindow>>kitty,x\nactivewindow>>firefox,Hi, there\nactivewindow>>,\nactivewindow>>firefox,Other\nactivewindow>>kitty,x\nactivewindow>>,\n" >> hFlush h >> threadDelay 3000000
        race_ (watchFocus (Hyprland folder) (atomically . writeTChan heard)) $ do
          got <- timeout 2000000 (replicateM 4 (atomically (readTChan heard)))
          got `shouldBe` Just ["kitty", "firefox", "kitty", ""]

    describe "serving a layout" $ do
      let say t = plain { label = Just (Label t "" 14 (PixelRGB8 255 255 255) Centred Middle) }
          button t as = Button 1 (M.singleton 1 (Face (say t) as))
          two dim = (\ps d t -> Layout ps M.empty 1 80 d t M.empty M.empty) (M.fromList [ (1, M.fromList [(Key 0, button "go" [GoTo 2]), (Key 1, button "gone" [GoTo 7])])
                                       , (2, M.fromList [(Key 3, button "back" [GoTo 1])]) ]) dim 10
          down k = Just (B.pack ([1, 0, 15, 0] ++ [if i == k then 1 else 0 | i <- [0 .. 14 :: Int]]))
          up = down (-1)
          keysSent = fmap (map (fromIntegral . fst) . images)
          brights bs = [B.index b 2 | b <- reverse bs, B.take 2 b == B.pack [3, 8]]
          with l act = do
            (t, sent, input) <- fake 0
            notes <- newIORef []
            view <- newTVarIO (open l)
            _ <- timeout 5000000 (runDeck originalV2 t (\d -> race_ (serve (\n -> atomicModifyIORef'_ notes (n :)) view d) (act sent input view)))
            (,) <$> readIORef sent <*> (reverse <$> readIORef notes)
          forget sent = threadDelay 250000 >> writeIORef sent []
      it "draws the page it is sent to, and only what changed" $ do
        (_, notes) <- with (two Nothing) $ \sent input _ -> do
          forget sent
          putMVar input (down 0) >> putMVar input up >> threadDelay 250000
          ks <- keysSent (readIORef sent)
          Data.List.sort (Data.List.nub ks) `shouldBe` [0, 1, 3 :: Int]
        notes `shouldBe` [NowShowing 1, NowShowing 2]
      it "follows changes made elsewhere, and reports dead ends" $ do
        (_, notes) <- with (two Nothing) $ \sent input view -> do
          let goes n = do            -- on to another page, until a key there is drawn
                writeIORef sent []
                atomically (modifyTVar' view (\v -> v { page = n }))
                let drawnYet = any ((== (if n == 1 then 0 else 3)) . fst) . images <$> readIORef sent
                    wait' = drawnYet >>= \ok -> unless ok (threadDelay 10000 >> wait')
                wait'
          threadDelay 100000 >> goes 2 >> goes 1
          putMVar input (down 1) >> threadDelay 400000
        notes `shouldBe` [NowShowing 1, NowShowing 2, NowShowing 1, NoSuch (GoTo 7)]
      it "dims when idle, and the press that wakes it does nothing else" $ do
        (sent, notes) <- with (two (Just 1)) $ \sent input _ -> do
          let waitFor n = do
                seen <- length . brights <$> readIORef sent
                unless (seen >= n) $ threadDelay 10000 >> waitFor (n :: Int)
          waitFor 2 >> putMVar input (down 0) >> waitFor 3
        brights sent `shouldBe` [80, 8, 80]
        notes `shouldBe` [NowShowing 1]
      it "dims when told to, until told otherwise or a key is pressed" $ do
        let turn n = \v -> v { page = n }
            set f view = atomically (modifyTVar' view f) >> threadDelay 100000
        (sent, _) <- with (two Nothing) $ \_ input view -> do
          threadDelay 100000
          set (\v -> v { rest = Asleep }) view
          set (turn 2) view                       -- an application's page, say
          rest <$> readTVarIO view `shouldReturn` Asleep
          set (\v -> v { rest = Awake }) view
          set (\v -> v { rest = Asleep }) view
          putMVar input (down 3) >> threadDelay 300000
          (\v -> (rest v, page v)) <$> readTVarIO view `shouldReturn` (Awake, 2)
        brights sent `shouldBe` [80, 8, 80, 8, 80]
      it "wakes from being idle when anything changes" $ do
        (sent, _) <- with (two (Just 1)) $ \_ _ view -> do
          threadDelay 1300000
          rest <$> readTVarIO view `shouldReturn` Idle
          atomically (modifyTVar' view (\v -> v { page = 2 })) >> threadDelay 200000
          rest <$> readTVarIO view `shouldReturn` Awake
        brights sent `shouldBe` [80, 8, 80]
      it "carries on when the deck refuses to change its brightness" $ do
        (t, sent, _) <- fake 0
        notes <- newIORef []
        let stubborn = t { writeFeature = \_ -> throwIO (Refused "feature write" "Pipe error") }
        _ <- timeout 300000 (runDeck originalV2 stubborn (\d -> newTVarIO (open (two Nothing)) >>= \v -> serve (\n -> atomicModifyIORef'_ notes (n :)) v d))
        map fst . images <$> readIORef sent >>= (`shouldContain` [0])
        readIORef notes >>= (`shouldSatisfy` any (\case { NoBrightness _ -> True; _ -> False }))
      it "passes on presses and releases, with the page they began on, but not one that wakes it" $ do
        (t, _, input) <- fake 0
        view <- newTVarIO (open (two (Just 1)) { pageNames = M.singleton 2 "Music" })
        heard <- newTVarIO []
        let (one, music) = (From 1 "Page 1" [], From 2 "Music" [])
            passed s p k = modifyTVar' heard ((s, p, k) :)
        _ <- timeout 5000000 (runDeck originalV2 t (\d -> race_ (serveWith passed (\_ -> pure ()) view d) $ do
          threadDelay 300000
          putMVar input (down 0) >> putMVar input up >> putMVar input (down 3) >> putMVar input up
          threadDelay 1600000                      -- long enough to dim
          putMVar input (down 0) >> putMVar input up >> threadDelay 200000
          putMVar input (down 1) >> threadDelay 200000))   -- still held at the end
        reverse <$> readTVarIO heard `shouldReturn`
          [ (Down, one, Key 0), (Up, one, Key 0), (Down, music, Key 3), (Up, music, Key 3)
          , (Down, one, Key 1), (Up, one, Key 1) ]
      it "runs commands, and says when it cannot" $ do
        let file = "dist-newstyle/ran me"
        _ <- try (removeFile file) :: IO (Either IOException ())
        (_, notes) <- with (two Nothing) { pages = M.singleton 1 (M.fromList
            [ (Key 0, button "a" [Run (pack ("sh -c 'echo \"$1\" > \"dist-newstyle/ran me\"' x 'it works'"))])
            , (Key 1, button "b" [Run "no-such-program"]) ]) } $ \_ input _ -> do
          putMVar input (down 0) >> putMVar input (down 1) >> threadDelay 300000
        readFile file `shouldReturn` "it works\n"
        [c | CommandFailed c _ <- notes] `shouldBe` ["no-such-program"]
      it "keeps the picture up, and reads it once, while its label is typed" $ do
        g <- newGallery 1 72 (\_ film -> pure film)
        let l t = plain { icon = Just (fixture "moving.webp"), label = (\x -> Label x "" 14 (PixelRGB8 255 255 255) Centred Middle) <$> t }
            lettered t = Layout (M.singleton 1 (M.singleton (Key 4) (Button 1 (M.singleton 1 (Face (l t) []))))) M.empty 1 80 Nothing 10 M.empty M.empty
        a <- art g (l Nothing) >>= wait
        b <- art g (l (Just "Hi")) >>= wait
        (map frameMillis (toList (frames a)) == map frameMillis (toList (frames b)), a == b) `shouldBe` (True, False)
        length <$> keepOnly g (S.singleton (l Nothing)) `shouldReturn` 1
        (sent, _) <- with (lettered Nothing) $ \sent _ view -> do
          forget sent
          forM_ ["H", "Ha", "Ham"] $ \t -> atomically (modifyTVar' view (\v -> v { layout = lettered (Just t) })) >> threadDelay 30000
          threadDelay 200000
        let dark = (nativeBytes (frameShown (NE.head (frames (solid originalV2 (PixelRGB8 0 0 0))))))
        [() | x <- sent, B.index x 1 == 7, B.take (B.length dark) (B.drop 8 x) == dark] `shouldBe` []
      it "shows a picture again when its file changes, and only then" $ do
        let file = "dist-newstyle/changing.webp"
            pictured = blank { pages = M.singleton 1 (M.singleton (Key 4) (Button 1 (M.singleton 1 (Face plain { icon = Just file } [])))) }
            keys sent = [B.index x 2 | x <- sent, B.index x 0 == 2]
        createDirectoryIfMissing True "dist-newstyle"
        copyFile (fixture "still.webp") file
        _ <- with pictured $ \sent _ _ -> do
          threadDelay 300000 >> forget sent >> threadDelay 2300000
          keys <$> readIORef sent `shouldReturn` []
          writeFile (file <> ".new") "" >> copyFile (fixture "corner.png") (file <> ".new") >> renameFile (file <> ".new") file
          threadDelay 2500000
          S.fromList . keys <$> readIORef sent `shouldReturn` S.singleton 4
        pure ()
      it "shows a label when the picture is missing" $ do
        let lost = (two Nothing) { pages = M.singleton 1 (M.singleton (Key 2) (Button 1 (M.singleton 1 (Face (say "x") { icon = Just "/nowhere.png" } [])))) }
        (sent, notes) <- with lost $ \_ _ _ -> threadDelay 300000
        length [() | BadPicture _ <- notes] `shouldBe` 1
        map fst (images sent) `shouldContain` [2]

    describe "a running deck" $ do
      it "plays to time and stops on the last frame" $ do
        (t, sent, _) <- fake 0
        runDeck originalV2 t $ \d -> do
          setKey d (Key 1) (Animation (Times 2) (fmap (\i -> Frame 50 (Native (B.pack [i]))) (pure 1 <> pure 2 <> pure 3)))
          threadDelay 450000
        got <- images <$> readIORef sent
        map snd got `shouldBe` [1, 2, 3, 1, 2, 3]
      it "drops frames, not time, when USB is slow" $ do
        (t, sent, _) <- fake 40000
        runDeck originalV2 t $ \d -> do
          setKey d (Key 0) (Animation (Times 1) (fmap (\i -> Frame 10 (Native (B.pack [i]))) (foldr1 (<>) (map pure [1 .. 40]))))
          setKey d (Key 5) (still (Native (B.pack [99])))
          threadDelay 600000
        got <- images <$> readIORef sent
        length got `shouldSatisfy` (< 20)
        last [v | (0, v) <- got] `shouldBe` 40
        take 3 got `shouldSatisfy` elem (5, 99)
      it "replaces an animation cleanly" $ do
        (t, sent, _) <- fake 0
        runDeck originalV2 t $ \d -> do
          setKey d (Key 0) (Animation Forever (pure (Frame 10 (Native (B.pack [1]))) <> pure (Frame 10 (Native (B.pack [2])))))
          threadDelay 60000
          setKey d (Key 0) (still (Native (B.pack [9])))
          threadDelay 100000
        (snd . last . images <$> readIORef sent) `shouldReturn` 9
      it "delivers events" $ do
        (t, _, input) <- fake 0
        got <- runDeck originalV2 t $ \d -> do
          putMVar input (Just (B.pack ([1, 0, 15, 0, 1] ++ replicate 14 0)))
          timeout 1000000 (atomically (nextEvent d))
        got `shouldBe` Just (KeyDown (Key 0))
      it "stops the action when the deck is unplugged" $ do
        (t, _, input) <- fake 0
        r <- timeout 2000000 . try $ runDeck originalV2 t (\_ -> putMVar input Nothing >> threadDelay 10000000)
        case r of
          Just (Left (Refused _ _)) -> pure ()
          _ -> expectationFailure "expected Refused"
      forM_ [("asked to stop", sigTERM), ("its terminal closes", sigHUP)] $ \(when', signal) ->
        it ("puts the deck in order when " <> when') $ do
          (t, sent, _) <- fake 0
          r <- try (stoppingCleanly (runDeck originalV2 t (\_ -> raiseSignal signal >> threadDelay 2000000)))
          r `shouldBe` Left UserInterrupt
          (map (B.take 2) . take 1 <$> readIORef sent) `shouldReturn` [B.pack [3, 2]]
      it "refuses keys that are not there" $ do
        (t, _, _) <- fake 0
        runDeck mini t (\d -> clearKey d (Key 6)) `shouldThrow` (\(NoSuchKey k) -> k == Key 6)

atomicModifyIORef'_ :: IORef a -> (a -> a) -> IO ()
atomicModifyIORef'_ r f = atomicModifyIORef' r (\a -> (f a, ()))

renamed :: View -> View
renamed = renamePage 2 "\1052\1091\1079\1099\1082\1072 \"x\""

complement8 :: Word8 -> Word8
complement8 = (255 -)

fixture :: FilePath -> FilePath
fixture = ("test/fixtures/" <>)

render :: Report -> String
render r = unwords [kind, show (B.length b), concatMap (printf "%02x") (B.unpack (B.dropWhileEnd (== 0) b))]
  where (kind, b) = case r of { Output x -> ("o", x); Feature x -> ("f", x) }

perform :: Spec -> String -> [Report]
perform spec what = case words (map (\c -> if c == ',' then ' ' else c) what) of
  ["brightness", n] -> brightness spec (read n)
  ["reset", _]      -> resetDeck spec
  ["stream", _]     -> resetKeyStream spec
  ["image", k, n]   -> keyImage spec (Key (read k)) (B.pack [fromIntegral (i * 7 `mod` 251 + 1) | i <- [0 .. read n - 1 :: Int]])
  _                 -> error what

rgb :: FilePath -> IO (Image PixelRGB8)
rgb f = readImage (fixture f) >>= either fail (pure . convertRGB8)

same :: Image PixelRGB8 -> Image PixelRGB8 -> Expectation
same a b = unless (imageWidth a == imageWidth b && imageData a == imageData b) $ expectationFailure "pictures differ"

-- Colour under full transparency is meaningless, so it may differ.
alphaSame :: Image PixelRGBA8 -> Image PixelRGBA8 -> Expectation
alphaSame a b = [(x, y, p, q) | y <- [0 .. imageHeight b - 1], x <- [0 .. imageWidth b - 1]
                , let { p = pixelAt a x y; q = pixelAt b x y }, vis p /= vis q] `shouldBe` []
  where vis p@(PixelRGBA8 _ _ _ o) = if o == 0 then PixelRGBA8 0 0 0 0 else p

-- | A deck that records what it is sent, taking a while over each write.
-- Putting Nothing in its input unplugs it.
fake :: Int -> IO (Transport, IORef [ByteString], MVar (Maybe ByteString))
fake micros = do
  sent  <- newIORef []
  input <- newEmptyMVar
  pure ( Transport
    { writeOutput  = \b -> threadDelay micros >> atomicModifyIORef'_ sent (b :)
    , writeFeature = \b -> atomicModifyIORef'_ sent (b :)
    , readFeature  = \_ n -> pure (B.replicate n 0)
    -- Not 'timeout' around 'takeMVar': now and then that takes a report and
    -- still times out, and the key press is lost.
    , readInput    = tryTakeMVar input >>= \case
        Just Nothing  -> throwIO (Refused "read" "No such device")
        Just (Just b) -> pure (Just b)
        Nothing       -> Nothing <$ threadDelay 2000
    }, sent, input )

-- | Key and first image byte, in the order sent.
images :: [ByteString] -> [(Word8, Word8)]
images bs = [(B.index b 2, B.index b 8) | b <- reverse bs, B.index b 1 == 7]
