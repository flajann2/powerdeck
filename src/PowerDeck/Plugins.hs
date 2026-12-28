{-# LANGUAGE CPP #-}
-- | Lets other programs take part, if PowerDeck was built with the @plugins@
-- flag. Without it there is nothing here, and nothing extra to install.
module PowerDeck.Plugins (withPlugins) where

#ifdef PLUGINS
import PowerDeck.Plugins.Router (withPlugins)
#else
import PowerDeck.Station (Station)

-- | Just runs the action.
withPlugins :: (String -> IO ()) -> Station -> IO a -> IO a
withPlugins _ _ = id
#endif
