module Matterhorn.Clipboard
  ( copyToClipboard
  )
where

import           Prelude ()
import           Matterhorn.Prelude

import           Control.Exception ( try )
import qualified Data.Text as T
import           System.Hclip ( setClipboard, ClipboardException(..) )

import           Matterhorn.Types
import           Matterhorn.WSL ( isWSL, waylandCopyText, waylandSession, wslCopyText )


copyToClipboard :: Text -> MH ()
copyToClipboard txt = do
  wsl <- liftIO isWSL
  wayland <- liftIO waylandSession
  if wsl then copyViaWindows txt
  else if wayland then copyVia waylandCopyText txt
  else copyViaHclip txt

-- | Copy with a native clipboard tool (wl-copy on Wayland desktops).
copyVia :: (Text -> IO (Either Text ())) -> Text -> MH ()
copyVia tool txt = do
  result <- liftIO $ tool txt
  case result of
    Left err -> mhError $ ClipboardError err
    Right () -> return ()

-- | Under WSL there is no X11 clipboard; use the Windows one.
copyViaWindows :: Text -> MH ()
copyViaWindows txt = do
  result <- liftIO $ wslCopyText txt
  case result of
    Left err -> mhError $ ClipboardError err
    Right () -> return ()

copyViaHclip :: Text -> MH ()
copyViaHclip txt = do
  result <- liftIO $ try $ setClipboard $ T.unpack txt
  case result of
    Left e -> do
      let errMsg = case e of
            UnsupportedOS _ ->
              "Matterhorn does not support yanking on this operating system."
            NoTextualData ->
              "Textual data is required to set the clipboard."
            MissingCommands cmds ->
              "Could not set clipboard due to missing one of the " <>
              "required program(s): " <> (T.pack $ show cmds)
      mhError $ ClipboardError errMsg
    Right () ->
      return ()
