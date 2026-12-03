module Matterhorn.State.ThreadStatus
  ( fetchThreadStatus
  , receiveThreadStatus
  )
where

import           Prelude ()
import           Matterhorn.Prelude

import           Control.Exception ( Handler(..), catches )
import qualified Data.Aeson as A
import           Data.List ( foldl' )
import qualified Data.Text as T
import           Data.Text.Encoding ( encodeUtf8 )
import           Lens.Micro.Platform ( (.=), (%=) )

import           Network.Mattermost.Endpoints ( mmGetPluginJSON )
import           Network.Mattermost.Exceptions
import           Network.Mattermost.Types ( PostId, idString )

import           Matterhorn.State.Async
import           Matterhorn.State.Common ( invalidateChannelRenderingCache, invalidateMessageRenderingCacheByPostId )
import           Matterhorn.ThreadStatus
import           Matterhorn.Types


fetchThreadStatus :: PostId -> MH ()
fetchThreadStatus pId = do
    session <- getSession
    let fetch = do
            StatusResponse updates serverNow <- mmGetPluginJSON "com.custom.thread-topic"
                "/api/v1/thread-status" [("thread_id", T.unpack $ idString pId)] session
            now <- currentMillis
            return $ Just $ Work "fetchThreadStatus" $ do
                csBridgeNow %= max now
                csBridgeStatuses %= \states -> foldl' (flip $ updateBridgeStatus now serverNow) states updates
                forM_ (listToMaybe updates) invalidateStatus
        unavailable err = return $ Just $ Work "fetchThreadStatus" $
            mhLog LogGeneral $ "Thread status unavailable: " <> T.pack (show err)
    doAsyncWith Preempt $ fetch `catches`
        [ Handler (unavailable :: HTTPResponseException -> IO (Maybe Work))
        , Handler (unavailable :: MattermostError -> IO (Maybe Work))
        , Handler (unavailable :: JSONDecodeException -> IO (Maybe Work))
        , Handler (unavailable :: ContentTypeException -> IO (Maybe Work))
        ]

receiveThreadStatus :: Text -> MH ()
receiveThreadStatus payload =
    case A.eitherDecodeStrict' (encodeUtf8 payload) of
        Left err -> mhLog LogWebsocket $ "Invalid thread status: " <> T.pack err
        Right update -> do
            now <- liftIO currentMillis
            csBridgeNow .= now
            csBridgeStatuses %= updateBridgeStatus now (updatedAt update) update
            invalidateStatus update

invalidateStatus :: StatusUpdate -> MH ()
invalidateStatus update = do
    invalidateChannelRenderingCache (statusChannel update)
    invalidateMessageRenderingCacheByPostId (statusThread update)
