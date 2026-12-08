module Matterhorn.Events.ThreadWindow
  ( onEventThreadWindow
  )
where

import Prelude ()
import Matterhorn.Prelude

import qualified Graphics.Vty as Vty
import Brick.Keybindings ( onEvent )
import Lens.Micro.Platform (Lens')

import Network.Mattermost.Types (TeamId)

import Matterhorn.Types
import Matterhorn.Events.MessageInterface
import Matterhorn.State.ThreadWindow ( loadOlderThreadReplies )

onEventThreadWindow :: TeamId -> Vty.Event -> MH Bool
onEventThreadWindow tId ev = do
    let ti :: Lens' ChatState ThreadInterface
        ti = unsafeThreadInterface tId

    mode <- use (ti.miMode)
    if mode `elem` [Compose, MessageSelect]
        then handleEventWith [ mhHandleKeyboardEvent $ \kc -> unsafeKeyDispatcher kc
                                   [onEvent LoadMoreEvent "Load older thread replies" $ loadOlderThreadReplies tId]
                             , handleMessageInterfaceEvent tId ti
                             ] ev
        else handleMessageInterfaceEvent tId ti ev
