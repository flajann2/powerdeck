-- | Just enough GTK 4 for PowerDeck, straight from its C interface.
--
-- That interface is stable for all of GTK 4, so this builds in seconds with any
-- compiler and any GTK 4 from 4.12, where generated bindings would depend on
-- both. Everything must be called from the main thread, and nothing here knows
-- one kind of object from another, so it stays behind this module.
--
-- All imports are @safe@: almost any of them may emit a signal and so call back
-- into Haskell.
module Gtk where

import Codec.Picture (Image (..), PixelRGB8 (..), PixelRGBA8)
import Control.Monad
import Data.ByteString qualified as B
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Text.Foreign qualified as T
import Data.Vector.Storable qualified as V
import Foreign
import Foreign.C

type Object = Ptr ()

foreign import ccall safe "gtk_application_new" c_application :: CString -> CInt -> IO Object
foreign import ccall safe "g_application_run" c_run :: Object -> CInt -> Ptr () -> IO CInt
foreign import ccall safe "g_application_register" c_register :: Object -> Ptr () -> Ptr () -> IO CInt
foreign import ccall safe "g_application_get_is_remote" c_isRemote :: Object -> IO CInt
foreign import ccall safe "g_application_activate" c_activate :: Object -> IO ()
foreign import ccall safe "g_application_hold" c_hold :: Object -> IO ()
foreign import ccall safe "g_application_get_dbus_connection" c_dbus :: Object -> IO Object
foreign import ccall safe "ui_flush" c_flush :: Object -> IO ()
foreign import ccall safe "ui_notify" c_notify :: Object -> CString -> CString -> IO ()
foreign import ccall safe "tray_start" c_trayStart :: Object -> FunPtr (CInt -> IO ()) -> IO ()
foreign import ccall safe "tray_look" c_trayLook :: CString -> Ptr Word8 -> Ptr CInt -> CInt -> IO ()
foreign import ccall safe "tray_dim" c_trayDim :: CInt -> CInt -> IO ()
foreign import ccall safe "tray_shown" c_trayShown :: IO CInt
foreign import ccall safe "gtk_widget_get_visible" c_isVisible :: Object -> IO CInt
foreign import ccall "wrapper" callChosen :: (CInt -> IO ()) -> IO (FunPtr (CInt -> IO ()))
foreign import ccall "wrapper" callClose :: (Object -> Ptr () -> IO CInt) -> IO (FunPtr (Object -> Ptr () -> IO CInt))
foreign import ccall safe "g_application_quit" quit :: Object -> IO ()
foreign import ccall safe "gtk_application_window_new" applicationWindow :: Object -> IO Object
foreign import ccall safe "gtk_application_get_active_window" activeWindow :: Object -> IO Object
foreign import ccall safe "gtk_window_present" present :: Object -> IO ()
foreign import ccall safe "gtk_window_set_title" c_title :: Object -> CString -> IO ()
foreign import ccall safe "gtk_window_set_default_size" c_size :: Object -> CInt -> CInt -> IO ()
foreign import ccall safe "gtk_window_set_titlebar" setTitlebar :: Object -> Object -> IO ()
foreign import ccall safe "gtk_window_set_child" setWindowChild :: Object -> Object -> IO ()
foreign import ccall safe "gtk_header_bar_new" headerBar :: IO Object
foreign import ccall safe "gtk_header_bar_pack_start" packStart :: Object -> Object -> IO ()
foreign import ccall safe "gtk_header_bar_pack_end" packEnd :: Object -> Object -> IO ()
foreign import ccall safe "gtk_header_bar_set_title_widget" setTitleWidget :: Object -> Object -> IO ()
foreign import ccall safe "gtk_box_new" c_box :: CInt -> CInt -> IO Object
foreign import ccall safe "gtk_box_append" append :: Object -> Object -> IO ()
foreign import ccall safe "gtk_label_new" c_label :: CString -> IO Object
foreign import ccall safe "gtk_label_set_text" c_setLabel :: Object -> CString -> IO ()
foreign import ccall safe "gtk_label_set_xalign" c_xalign :: Object -> CFloat -> IO ()
foreign import ccall safe "gtk_label_set_wrap" c_wrap :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_label_set_ellipsize" c_ellipsize :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_label_set_max_width_chars" c_maxChars :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_button_new" button :: IO Object
foreign import ccall safe "gtk_button_new_with_label" c_buttonLabel :: CString -> IO Object
foreign import ccall safe "gtk_button_new_from_icon_name" c_buttonIcon :: CString -> IO Object
foreign import ccall safe "gtk_button_set_child" setButtonChild :: Object -> Object -> IO ()
foreign import ccall safe "gtk_button_set_label" c_setButtonLabel :: Object -> CString -> IO ()
foreign import ccall safe "gtk_menu_button_new" menuButton :: IO Object
foreign import ccall safe "gtk_menu_button_set_label" c_menuLabel :: Object -> CString -> IO ()
foreign import ccall safe "gtk_menu_button_set_popover" setPopover :: Object -> Object -> IO ()
foreign import ccall safe "gtk_popover_new" popover :: IO Object
foreign import ccall safe "gtk_popover_popdown" hidePopover :: Object -> IO ()
foreign import ccall safe "gtk_popover_set_child" setPopoverChild :: Object -> Object -> IO ()
foreign import ccall safe "gtk_entry_new" entry :: IO Object
foreign import ccall safe "gtk_entry_set_placeholder_text" c_placeholder :: Object -> CString -> IO ()
foreign import ccall safe "gtk_editable_set_text" c_setText :: Object -> CString -> IO ()
foreign import ccall safe "gtk_editable_get_text" c_getText :: Object -> IO CString
foreign import ccall safe "gtk_text_view_new" textView :: IO Object
foreign import ccall safe "gtk_text_view_get_buffer" textBuffer :: Object -> IO Object
foreign import ccall safe "gtk_text_view_set_accepts_tab" c_acceptsTab :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_text_buffer_set_text" c_setBuffer :: Object -> CString -> CInt -> IO ()
foreign import ccall safe "ui_buffer_text" c_bufferText :: Object -> IO CString
foreign import ccall safe "gtk_spin_button_new_with_range" c_spin :: CDouble -> CDouble -> CDouble -> IO Object
foreign import ccall safe "gtk_spin_button_get_value_as_int" c_getSpin :: Object -> IO CInt
foreign import ccall safe "gtk_spin_button_set_value" c_setSpin :: Object -> CDouble -> IO ()
foreign import ccall safe "gtk_scale_new_with_range" c_scale :: CInt -> CDouble -> CDouble -> CDouble -> IO Object
foreign import ccall safe "gtk_scale_set_draw_value" c_drawValue :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_range_get_value" c_getRange :: Object -> IO CDouble
foreign import ccall safe "gtk_range_set_value" c_setRange :: Object -> CDouble -> IO ()
foreign import ccall safe "gtk_switch_new" switch :: IO Object
foreign import ccall safe "gtk_switch_get_active" c_getSwitch :: Object -> IO CInt
foreign import ccall safe "gtk_switch_set_active" c_setSwitch :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_drop_down_new_from_strings" c_dropDown :: Ptr CString -> IO Object
foreign import ccall safe "gtk_string_list_new" c_strings :: Ptr CString -> IO Object
foreign import ccall safe "gtk_drop_down_set_model" c_setModel :: Object -> Object -> IO ()
foreign import ccall safe "gtk_drop_down_get_selected" c_getChoice :: Object -> IO CUInt
foreign import ccall safe "gtk_drop_down_set_selected" c_setChoice :: Object -> CUInt -> IO ()
foreign import ccall safe "gtk_color_dialog_new" colourDialog :: IO Object
foreign import ccall safe "gtk_color_dialog_set_with_alpha" c_withAlpha :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_color_dialog_button_new" c_colourButton :: Object -> IO Object
foreign import ccall safe "ui_set_colour" c_setColour :: Object -> CInt -> CInt -> CInt -> IO ()
foreign import ccall safe "ui_get_colour" c_getColour :: Object -> Ptr CInt -> IO ()
foreign import ccall safe "gtk_font_dialog_new" fontDialog :: IO Object
foreign import ccall safe "gtk_font_dialog_button_new" c_fontButton :: Object -> IO Object
foreign import ccall safe "gtk_font_dialog_button_set_level" c_fontLevel :: Object -> CInt -> IO ()
foreign import ccall safe "ui_set_font" c_setFont :: Object -> CString -> IO ()
foreign import ccall safe "ui_get_font" c_getFont :: Object -> IO CString
foreign import ccall safe "gtk_scrolled_window_new" scrolled :: IO Object
foreign import ccall safe "gtk_scrolled_window_set_child" setScrolledChild :: Object -> Object -> IO ()
foreign import ccall safe "gtk_scrolled_window_set_policy" c_policy :: Object -> CInt -> CInt -> IO ()
foreign import ccall safe "gtk_grid_new" grid :: IO Object
foreign import ccall safe "gtk_grid_attach" c_attach :: Object -> Object -> CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall safe "gtk_grid_set_row_spacing" c_rowSpacing :: Object -> CUInt -> IO ()
foreign import ccall safe "gtk_grid_set_column_spacing" c_columnSpacing :: Object -> CUInt -> IO ()
foreign import ccall safe "gtk_grid_remove" gridRemove :: Object -> Object -> IO ()
foreign import ccall safe "gtk_list_box_new" listBox :: IO Object
foreign import ccall safe "gtk_list_box_append" listAppend :: Object -> Object -> IO ()
foreign import ccall safe "gtk_list_box_remove" listRemove :: Object -> Object -> IO ()
foreign import ccall safe "gtk_list_box_get_row_at_index" c_rowAt :: Object -> CInt -> IO Object
foreign import ccall safe "gtk_list_box_select_row" selectRow :: Object -> Object -> IO ()
foreign import ccall safe "gtk_list_box_get_selected_row" selectedRow :: Object -> IO Object
foreign import ccall safe "gtk_list_box_row_get_index" c_rowIndex :: Object -> IO CInt
foreign import ccall safe "gtk_image_new" c_image :: IO Object
foreign import ccall safe "gtk_image_set_pixel_size" c_pixelSize :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_image_set_from_paintable" setPaintable :: Object -> Object -> IO ()
foreign import ccall safe "ui_texture" c_texture :: Ptr Word8 -> CInt -> CInt -> IO Object
foreign import ccall safe "gtk_widget_set_size_request" c_request :: Object -> CInt -> CInt -> IO ()
foreign import ccall safe "gtk_widget_set_hexpand" c_hexpand :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_widget_set_vexpand" c_vexpand :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_widget_set_halign" c_halign :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_widget_set_valign" c_valign :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_widget_set_overflow" c_overflow :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_widget_set_sensitive" c_sensitive :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_widget_set_visible" c_visible :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_widget_set_tooltip_text" c_tooltip :: Object -> CString -> IO ()
foreign import ccall safe "gtk_widget_add_css_class" c_addClass :: Object -> CString -> IO ()
foreign import ccall safe "gtk_widget_remove_css_class" c_removeClass :: Object -> CString -> IO ()
foreign import ccall safe "gtk_widget_add_controller" addController :: Object -> Object -> IO ()
foreign import ccall safe "gtk_drag_source_set_icon" c_dragIcon :: Object -> Object -> CInt -> CInt -> IO ()
foreign import ccall safe "ui_drag_source" dragSource :: IO Object
foreign import ccall safe "ui_carry_int" c_carry :: CInt -> IO Object
foreign import ccall safe "ui_drop_int" dropNumber :: IO Object
foreign import ccall safe "ui_drop_files" dropFiles :: IO Object
foreign import ccall safe "g_value_get_int" c_valueInt :: Ptr () -> IO CInt
foreign import ccall safe "ui_first_file" c_firstFile :: Ptr () -> IO CString
foreign import ccall safe "ui_pick_icon" c_pickIcon :: Object -> CString -> FunPtr (Object -> Object -> Ptr () -> IO ()) -> IO ()
foreign import ccall safe "ui_picked_icon" c_pickedIcon :: Object -> Object -> IO CString
foreign import ccall safe "ui_pick_settings" c_pickSettings :: Object -> CString -> FunPtr (Object -> Object -> Ptr () -> IO ()) -> IO ()
foreign import ccall safe "ui_picked_settings" c_pickedSettings :: Object -> Object -> CInt -> IO CString
foreign import ccall safe "gtk_window_new" newWindow :: IO Object
foreign import ccall safe "gtk_window_set_modal" c_modal :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_window_set_transient_for" c_transient :: Object -> Object -> IO ()
foreign import ccall safe "gtk_window_destroy" destroyWindow :: Object -> IO ()
foreign import ccall safe "gtk_window_set_default_widget" defaultWidget :: Object -> Object -> IO ()
foreign import ccall safe "gtk_text_view_set_editable" c_editable :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_text_view_set_cursor_visible" c_cursor :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_text_view_set_wrap_mode" c_wrapMode :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_text_view_set_monospace" c_monospace :: Object -> CInt -> IO ()
foreign import ccall safe "gtk_widget_grab_focus" grabFocus :: Object -> IO CInt
foreign import ccall safe "ui_css" c_css :: CString -> IO ()
foreign import ccall safe "g_free" c_free :: Ptr a -> IO ()
foreign import ccall safe "g_object_unref" unref :: Object -> IO ()
foreign import ccall safe "ui_connect" c_connect :: Object -> CString -> FunPtr a -> IO ()
foreign import ccall safe "ui_shortcut" c_shortcut :: Object -> CString -> FunPtr (Object -> Ptr () -> Ptr () -> IO CInt) -> IO ()
foreign import ccall safe "ui_on_every_key" c_onEveryKey :: Object -> FunPtr (CInt -> CInt -> CString -> CInt -> CInt -> IO CInt) -> IO ()
foreign import ccall safe "ui_keep_shortcuts" c_keepShortcuts :: Object -> CInt -> IO ()
foreign import ccall "wrapper" callKey :: (CInt -> CInt -> CString -> CInt -> CInt -> IO CInt) -> IO (FunPtr (CInt -> CInt -> CString -> CInt -> CInt -> IO CInt))
foreign import ccall safe "ui_every" c_every :: CUInt -> FunPtr (Ptr () -> IO CInt) -> IO ()

foreign import ccall "wrapper" call2 :: (Object -> Ptr () -> IO ()) -> IO (FunPtr (Object -> Ptr () -> IO ()))
foreign import ccall "wrapper" call3 :: (Object -> Ptr () -> Ptr () -> IO ()) -> IO (FunPtr (Object -> Ptr () -> Ptr () -> IO ()))
foreign import ccall "wrapper" callShortcut :: (Object -> Ptr () -> Ptr () -> IO CInt) -> IO (FunPtr (Object -> Ptr () -> Ptr () -> IO CInt))
foreign import ccall "wrapper" callPrepare :: (Object -> CDouble -> CDouble -> Ptr () -> IO Object) -> IO (FunPtr (Object -> CDouble -> CDouble -> Ptr () -> IO Object))
foreign import ccall "wrapper" callDrop :: (Object -> Ptr () -> CDouble -> CDouble -> Ptr () -> IO CInt) -> IO (FunPtr (Object -> Ptr () -> CDouble -> CDouble -> Ptr () -> IO CInt))
foreign import ccall "wrapper" callTick :: (Ptr () -> IO CInt) -> IO (FunPtr (Ptr () -> IO CInt))

-- Text ------------------------------------------------------------------------

with' :: Text -> (CString -> IO a) -> IO a
with' = T.withCString

string :: String -> (CString -> IO a) -> IO a
string = withCString

fromC :: CString -> IO Text
fromC p = decodeUtf8With lenientDecode <$> B.packCString p

-- | Takes over a string that GLib allocated.
owned :: CString -> IO (Maybe Text)
owned p | p == nullPtr = pure Nothing
        | otherwise = Just <$> fromC p <* c_free p

flag :: Bool -> CInt
flag = fromBool

-- Signals ---------------------------------------------------------------------

-- | For signals that pass nothing but their object.
on :: Object -> String -> IO () -> IO ()
on object signal act = string signal $ \s -> c_connect object s =<< call2 (\_ _ -> act)

-- | For those that pass one thing more, @notify::…@ among them.
on1 :: Object -> String -> (Ptr () -> IO ()) -> IO ()
on1 object signal act = string signal $ \s -> c_connect object s =<< call3 (\_ x _ -> act x)

-- | For keys such as @\<Control>c@, pressed while the widget has the focus.
onKeys :: Object -> String -> IO () -> IO ()
onKeys w keys act = string keys $ \k -> c_shortcut w k =<< callShortcut (\_ _ _ -> 1 <$ act)

-- | One key, as the window gets it.
data KeyEvent = KeyEvent
  { goesDown :: Bool
  , keyCode :: Int
  , keySymbol :: String
  , keyCharacter :: Maybe Char
  , withControl, withAlt, withShift, withSuper :: Bool
  }

-- | Every key in the window, before anything in it sees them. True keeps it
-- from the rest. For as long as the window lives.
onEveryKey :: Object -> (KeyEvent -> IO Bool) -> IO ()
onEveryKey w act = c_onEveryKey w =<< callKey (\d code name c held -> do
  symbol <- peekCString name
  flag <$> act KeyEvent
    { goesDown = d /= 0, keyCode = fromIntegral code, keySymbol = symbol
    , keyCharacter = if c == 0 then Nothing else Just (toEnum (fromIntegral c))
    , withControl = testBit held 0, withAlt = testBit held 1, withShift = testBit held 2, withSuper = testBit held 3 })

-- | Whether the window gets the keys that the desktop would act on.
keepShortcuts :: Object -> Bool -> IO ()
keepShortcuts w = c_keepShortcuts w . flag

-- | Again and again, for as long as it says so.
every :: Int -> IO Bool -> IO ()
every ms act = c_every (fromIntegral ms) =<< callTick (\_ -> flag <$> act)

-- Widgets ---------------------------------------------------------------------

-- | Runs as the only one of its name. If another already does, it is asked to
-- show itself, unless told not to, and this one is done without having started.
runApplication :: String -> Bool -> (Object -> IO ()) -> (Object -> IO ()) -> (IO Int -> IO Int) -> IO Int
runApplication name ask startup activate around = do
  app <- string name (`c_application` 0)
  _ <- c_register app nullPtr nullPtr
  remote <- c_isRemote app
  if remote /= 0 then 0 <$ when ask (c_activate app >> c_flush app) else do
    c_hold app                     -- closing the window is not the end
    startup app
    on app "activate" (activate app)
    around (fromIntegral <$> c_run app 0 nullPtr)

-- | The connection to the rest of the desktop. Null if there is none.
desktopBus :: Object -> IO Object
desktopBus = c_dbus

notify :: Object -> Text -> Text -> IO ()
notify app title body = with' title $ \t -> with' body $ \b -> c_notify app t b

-- | Puts the icon in the status bar. 1 means it was asked to open, 2 to
-- quit, 4 to dim the deck or wake it.
startTray :: Object -> (Int -> IO ()) -> IO ()
startTray bus act = c_trayStart bus =<< callChosen (act . fromIntegral)

trayLook :: Text -> [Image PixelRGBA8] -> IO ()
trayLook tip images = with' tip $ \t -> V.unsafeWith (V.concat (map imageData images)) $ \p ->
  withArray (map (fromIntegral . imageWidth) images) $ \sides ->
    c_trayLook t p sides (fromIntegral (length images))

-- | Whether there is a deck to dim, and if so whether it is.
trayDim :: Maybe Bool -> IO ()
trayDim dim = c_trayDim (flag (dim /= Nothing)) (flag (dim == Just True))

trayShown :: IO Bool
trayShown = (/= 0) <$> c_trayShown

-- | Asked to close, it only hides, and the action runs.
hidesOnClose :: Object -> IO () -> IO ()
hidesOnClose w act = string "close-request" $ \s -> c_connect w s =<< callClose (\_ _ -> 1 <$ (visible w False >> act))

isVisible :: Object -> IO Bool
isVisible = fmap (/= 0) . c_isVisible

windowTitle :: Object -> Text -> IO ()
windowTitle w t = with' t (c_title w)

windowSize :: Object -> Int -> Int -> IO ()
windowSize w a b = c_size w (fromIntegral a) (fromIntegral b)

row, column :: Int -> [IO Object] -> IO Object
row = boxed 0
column = boxed 1

boxed :: CInt -> Int -> [IO Object] -> IO Object
boxed way gap children = do
  b <- c_box way (fromIntegral gap)
  mapM_ (append b =<<) children
  pure b

text :: Text -> IO Object
text t = with' t c_label >>= \l -> l <$ c_xalign l 0

setLabel :: Object -> Text -> IO ()
setLabel l t = with' t (c_setLabel l)

wrapping :: Int -> Object -> IO ()
wrapping chars l = c_wrap l 1 >> c_maxChars l (fromIntegral chars)

ellipsized :: Object -> IO ()
ellipsized l = c_ellipsize l 3

textButton, iconButton :: String -> IO Object
textButton t = string t c_buttonLabel
iconButton t = string t c_buttonIcon

setButtonText :: Object -> Text -> IO ()
setButtonText b t = with' t (c_setButtonLabel b)

setText :: Object -> Text -> IO ()
setText e t = with' t (c_setText e)

getText :: Object -> IO Text
getText e = fromC =<< c_getText e

setBuffer :: Object -> Text -> IO ()
setBuffer b t = with' t $ \p -> c_setBuffer b p (-1)

getBuffer :: Object -> IO Text
getBuffer b = maybe mempty id <$> (owned =<< c_bufferText b)

spin :: Int -> Int -> Int -> IO Object
spin a b s = c_spin (fromIntegral a) (fromIntegral b) (fromIntegral s)

getSpin :: Object -> IO Int
getSpin = fmap fromIntegral . c_getSpin

setSpin :: Object -> Int -> IO ()
setSpin s = c_setSpin s . fromIntegral

slider :: Int -> Int -> Int -> IO Object
slider a b s = do
  w <- c_scale 0 (fromIntegral a) (fromIntegral b) (fromIntegral s)
  w <$ c_drawValue w 1

getSlider :: Object -> IO Int
getSlider = fmap round . c_getRange

setSlider :: Object -> Int -> IO ()
setSlider s = c_setRange s . fromIntegral

getSwitch :: Object -> IO Bool
getSwitch = fmap (/= 0) . c_getSwitch

setSwitch :: Object -> Bool -> IO ()
setSwitch s = c_setSwitch s . flag

withStrings :: [Text] -> (Ptr CString -> IO a) -> IO a
withStrings ts act = go ts []
  where go [] done = withArray0 nullPtr (reverse done) act
        go (t : rest) done = with' t (\p -> go rest (p : done))

dropDown :: [Text] -> IO Object
dropDown ts = withStrings ts c_dropDown

setChoices :: Object -> [Text] -> IO ()
setChoices d ts = do
  m <- withStrings ts c_strings
  c_setModel d m >> unref m

getChoice :: Object -> IO Int
getChoice = fmap fromIntegral . c_getChoice

setChoice :: Object -> Int -> IO ()
setChoice d = c_setChoice d . fromIntegral

colourButton :: IO Object
colourButton = do
  d <- colourDialog
  c_withAlpha d 0
  c_colourButton d

setColour :: Object -> PixelRGB8 -> IO ()
setColour b (PixelRGB8 r g bl) = c_setColour b (fromIntegral r) (fromIntegral g) (fromIntegral bl)

getColour :: Object -> IO PixelRGB8
getColour b = allocaArray 3 $ \p -> do
  c_getColour b p
  peekArray 3 p >>= \case
    [r, g, bl] -> pure (PixelRGB8 (fromIntegral r) (fromIntegral g) (fromIntegral bl))
    _ -> pure (PixelRGB8 0 0 0)

-- | Chooses family and style, not size.
fontButton :: IO Object
fontButton = do
  b <- c_fontButton =<< fontDialog
  b <$ c_fontLevel b 1

setFont :: Object -> Text -> IO ()
setFont b t = with' t (c_setFont b)

getFont :: Object -> IO Text
getFont b = maybe mempty id <$> (owned =<< c_getFont b)

-- | A window over another, which has to be dealt with first.
dialogOver :: Object -> Text -> Int -> Int -> IO Object
dialogOver window title a b = do
  w <- newWindow
  windowTitle w title
  windowSize w a b
  c_transient w window
  w <$ c_modal w 1

-- | Text to read and copy, not to change. Breaks lines anywhere, so that all of
-- it can be seen.
readOnly :: Text -> IO Object
readOnly t = do
  v <- textView
  c_editable v 0 >> c_cursor v 0 >> c_wrapMode v 3 >> c_monospace v 1
  b <- textBuffer v
  v <$ setBuffer b t

scrolling :: Object -> IO Object
scrolling child = do
  s <- scrolled
  c_policy s 2 1          -- never sideways, downwards when needed
  s <$ setScrolledChild s child

attach :: Object -> Object -> Int -> Int -> IO ()
attach g w x y = c_attach g w (fromIntegral x) (fromIntegral y) 1 1

gridGaps :: Object -> Int -> IO ()
gridGaps g n = c_rowSpacing g (fromIntegral n) >> c_columnSpacing g (fromIntegral n)

rowAt :: Object -> Int -> IO Object
rowAt l = c_rowAt l . fromIntegral

rowIndex :: Object -> IO Int
rowIndex = fmap fromIntegral . c_rowIndex

-- | A picture for the screen. Yours to 'unref'.
texture :: Image PixelRGB8 -> IO Object
texture (Image w h d) = V.unsafeWith d $ \p -> c_texture p (fromIntegral w) (fromIntegral h)

-- | A square that is always this big, whatever it shows.
picture :: Int -> IO Object
picture n = do
  p <- c_image
  c_pixelSize p (fromIntegral n)
  p <$ request n n p

-- Properties ------------------------------------------------------------------

request :: Int -> Int -> Object -> IO ()
request a b w = c_request w (fromIntegral a) (fromIntegral b)

expandX, expandY, centred, clipped, atStart, atEnd :: Object -> IO ()
expandX w = c_hexpand w 1
expandY w = c_vexpand w 1
centred w = c_halign w 3 >> c_valign w 3
clipped w = c_overflow w 1
atStart w = c_halign w 1
atEnd w = c_halign w 2

sensitive, visible :: Object -> Bool -> IO ()
sensitive w = c_sensitive w . flag
visible w = c_visible w . flag

tooltip :: Object -> Text -> IO ()
tooltip w t = with' t (c_tooltip w)

styled :: [String] -> Object -> IO ()
styled cs w = forM_ cs $ \c -> string c (c_addClass w)

setClass :: Object -> String -> Bool -> IO ()
setClass w c yes = string c (if yes then c_addClass w else c_removeClass w)

css :: String -> IO ()
css s = string s c_css

-- Drag and drop ---------------------------------------------------------------

-- | Lets a widget be dragged by number, looking like the picture given.
draggable :: Object -> Int -> IO Bool -> IO Object -> IO ()
draggable w n allowed icon = do
  s <- dragSource
  string "prepare" $ \sig -> c_connect s sig =<< callPrepare (\_ _ _ _ -> do
    ok <- allowed
    if not ok then pure nullPtr else do
      i <- icon
      when (i /= nullPtr) $ c_dragIcon s i 48 48
      c_carry (fromIntegral n))
  addController w s

onDropNumber :: Object -> (Int -> IO ()) -> IO ()
onDropNumber w act = do
  t <- dropNumber
  string "drop" $ \sig -> c_connect t sig =<< callDrop (\_ v _ _ _ -> 1 <$ (act . fromIntegral =<< c_valueInt v))
  addController w t

onDropFile :: Object -> (FilePath -> IO ()) -> IO ()
onDropFile w act = do
  t <- dropFiles
  string "drop" $ \sig -> c_connect t sig =<< callDrop (\_ v _ _ _ -> takePath act =<< c_firstFile v)
  addController w t
  where takePath f p | p == nullPtr = pure 0
                     | otherwise = 1 <$ (f =<< peekCString p <* c_free p)

-- | Asks for a picture file, starting near another.
pickIcon :: Object -> FilePath -> (FilePath -> IO ()) -> IO ()
pickIcon window near act = do
  done <- call3 $ \dialog result _ -> do
    p <- c_pickedIcon dialog (castPtr result)
    unless (p == nullPtr) $ act =<< (peekCString p <* c_free p)
  string near $ \n -> c_pickIcon window n done

-- | Asks for a file of settings to read, or with a name to suggest, to write.
pickSettings :: Object -> Maybe FilePath -> (FilePath -> IO ()) -> IO ()
pickSettings window name act = do
  done <- call3 $ \dialog result _ -> do
    p <- c_pickedSettings dialog (castPtr result) (flag (name /= Nothing))
    unless (p == nullPtr) $ act =<< (peekCString p <* c_free p)
  string (maybe "" id name) $ \n -> c_pickSettings window n done
