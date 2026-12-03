module Matterhorn.State.ThreadWindow
  ( openThreadWindow
  , openThreadWindowWhen
  , closeThreadWindow
  )
where

import Prelude ()
import Matterhorn.Prelude

import Control.Exception ( SomeException, try )
import qualified Data.HashMap.Strict as HM
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import Lens.Micro.Platform ( (.=), _Just )

import Network.Mattermost.Types (TeamId, PostId, ChannelId)
import qualified Network.Mattermost.Types as MM
import qualified Network.Mattermost.Endpoints as MM

import Matterhorn.Types
import Matterhorn.State.Common
import Matterhorn.State.ChannelThreads ( clearChannelThreadUnread )
import Matterhorn.State.Teams ( newThreadInterface )
import Matterhorn.State.ThreadStatus ( fetchThreadStatus )
import {-# SOURCE #-} Matterhorn.State.Messages

openThreadWindow :: TeamId -> ChannelId -> PostId -> MH ()
openThreadWindow tId cId pId = openThreadWindowWhen tId cId pId (return True) (const $ return ())

openThreadWindowWhen :: TeamId -> ChannelId -> PostId -> MH Bool -> (Bool -> MH ()) -> MH ()
openThreadWindowWhen tId cId pId shouldOpen done = do
    root <- preuse (maybeThreadInterface(tId)._Just.miRootPostId)
    if root == Just pId
        then do
            csTeam(tId).tsMessageInterfaceFocus .= FocusThread
            clearChannelThreadUnread cId pId
            fetchThreadStatus pId
            done True
        else doAsyncMM Preempt (try . MM.mmGetThread pId) $ \result -> Just $ Work "openThreadWindow" $ do
            allowed <- shouldOpen
            when allowed $ do
                opened <- case result of
                    Left (err :: SomeException) -> do
                        mhError $ GenericError $ "Could not open thread: " <> T.pack (show err)
                        return False
                    Right posts -> installThread posts
                done opened
    where
        installThread posts
            | HM.member pId (MM.postsPosts posts) = do
                let ordered = Seq.filter (`HM.member` MM.postsPosts posts) $ MM.postsOrder posts
                    validPosts = posts { MM.postsOrder = ordered }
                eventQueue <- use (csResources.crEventQueue)
                msgs <- installMessagesFromPosts (Just tId) validPosts
                knownChannel <- preuse (csChannel(cId))
                when (isJust knownChannel) $
                    mapM_ (addMessageToState False False . OldPost)
                          [ post | postId <- toList ordered
                                 , Just post <- [HM.lookup postId $ MM.postsPosts posts] ]
                scheduleUserFetches $ map UserFetchById $
                    catMaybes $ map MM.postUserId $ HM.elems $ MM.postsPosts posts

                st <- use id
                case getMessageForPostId st pId of
                    Just rootMsg | Just rootPost <- rootMsg^.mOriginalPost -> do
                        checker <- use (csResources.crSpellChecker)
                        ti <- liftIO $ newThreadInterface checker eventQueue tId cId rootMsg rootPost msgs
                        csTeam(tId).tsThreadInterface .= Just ti
                        csTeam(tId).tsMessageInterfaceFocus .= FocusThread
                        clearChannelThreadUnread cId pId
                        fetchThreadStatus pId
                        invalidateChannelRenderingCache cId
                        return True
                    _ -> missingRoot
            | otherwise = missingRoot
        missingRoot = do
            mhError $ GenericError "The thread root is no longer available."
            return False

closeThreadWindow :: TeamId -> MH ()
closeThreadWindow tId = do
    csTeam(tId).tsThreadBrowserReturn .= Nothing
    csTeam(tId).tsThreadInterface .= Nothing
    csTeam(tId).tsMessageInterfaceFocus .= FocusCurrentChannel
    mcId <- use (csCurrentChannelId(tId))
    case mcId of
        Just curId -> invalidateChannelRenderingCache curId
        Nothing -> return ()
