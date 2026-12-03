module Matterhorn.Command
  ( commandList
  , printArgSpec
  , dispatchCommand
  )
where

import Prelude ()
import Matterhorn.Prelude

import Network.Mattermost.Types ( TeamId, ChannelId, PostId )
import Matterhorn.Types ( MH, Cmd, CmdArgs, EditMode )

commandList :: [Cmd]
printArgSpec :: CmdArgs a -> Text
dispatchCommand :: TeamId -> ChannelId -> Maybe PostId -> EditMode -> Text -> MH ()
