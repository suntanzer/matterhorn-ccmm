{-# LANGUAGE BangPatterns #-}
module Matterhorn.State.ThreadWindow
  ( openThreadWindow
  , openThreadWindowWhen
  , loadOlderThreadReplies
  , selectThreadPost
  , closeThreadWindow
  , prepareThreadPage
  )
where

import Prelude ()
import Matterhorn.Prelude

import Control.Exception ( SomeException, try )
import Data.Foldable ( foldl' )
import qualified Data.HashMap.Strict as HM
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import Lens.Micro.Platform ( (.=), (%=), ix, _Just )

import Network.Mattermost.Types (TeamId, PostId, ChannelId, ServerTime)
import qualified Network.Mattermost.Types as MM
import qualified Network.Mattermost.Endpoints as MM

import Matterhorn.Types
import Matterhorn.State.Common
import Matterhorn.State.ChannelThreads ( clearChannelThreadUnread )
import Matterhorn.State.MessageSelect ( beginMessageSelect )
import Matterhorn.State.Teams ( newThreadInterface )
import Matterhorn.State.ThreadStatus ( fetchThreadStatus )

threadPageSize :: Int
threadPageSize = 60

openThreadWindow :: TeamId -> ChannelId -> PostId -> MH ()
openThreadWindow tId cId pId = openThreadWindowWhen tId cId pId (return True) (const $ return ())

openThreadWindowWhen :: TeamId -> ChannelId -> PostId -> MH Bool -> (Bool -> MH ()) -> MH ()
openThreadWindowWhen tId cId pId shouldOpen done = do
    root <- preuse (maybeThreadInterface(tId)._Just.miRootPostId)
    csTeam(tId).tsThreadOpenRequest .= Nothing
    if root == Just pId
        then focusThread >> done True
        else do
            request <- generateUUID
            csTeam(tId).tsThreadOpenRequest .= Just request
            doAsyncMM Preempt (try . MM.mmGetThreadPage pId threadPageSize Nothing) $
                \result -> Just $ Work "openThreadWindow" $ do
                    current <- preuse (csTeams.ix(tId).tsThreadOpenRequest)
                    when (current == Just (Just request)) $ do
                        csTeam(tId).tsThreadOpenRequest .= Nothing
                        allowed <- shouldOpen
                        when allowed $ do
                            opened <- case result of
                                Left err -> threadLoadError "Could not open thread: " err >> return False
                                Right page -> installThread request page
                            done opened
    where
        focusThread = do
            csTeam(tId).tsMessageInterfaceFocus .= FocusThread
            clearChannelThreadUnread cId pId
            fetchThreadStatus pId

        installThread request page = do
            let (posts, older) = prepareThreadPage pId cId Nothing page
            msgs <- threadPageMessages tId posts
            case findMessage (MessagePostId pId) msgs of
                Just rootMsg | Just rootPost <- rootMsg^.mOriginalPost -> do
                    releaseThreadRendering tId
                    eventQueue <- use (csResources.crEventQueue)
                    checker <- use (csResources.crSpellChecker)
                    ti <- liftIO $ newThreadInterface checker eventQueue tId cId rootMsg rootPost msgs
                    csTeam(tId).tsThreadInterface .= Just ti
                    csTeam(tId).tsThreadPager .= Just (ThreadPager request older False Nothing)
                    focusThread
                    invalidateChannelRenderingCache cId
                    return True
                _ -> do
                    mhError $ GenericError "The thread root is no longer available."
                    return False

-- The API orders the page newest first, with the root at the front
-- even on older pages. Only a reply can be a continuation cursor.
prepareThreadPage :: PostId -> ChannelId -> Maybe (PostId, ServerTime) -> MM.ThreadPage
                  -> (MM.Posts, Maybe (PostId, ServerTime))
prepareThreadPage root channel before page = (posts { MM.postsOrder = Seq.fromList ids }, cursor)
    where
        posts = MM.threadPagePosts page
        ids = [ pId | pId <- toList $ MM.postsOrder posts
                    , Just post <- [HM.lookup pId $ MM.postsPosts posts]
                    , MM.postChannelId post == channel
                    , if pId == root then isNothing before else MM.postRootId post == Just root
                    , Just pId /= (fst <$> before)
              ]
        cursor = do
            oldestId <- if MM.threadPageHasNext page then listToMaybe (reverse ids) else Nothing
            post <- HM.lookup oldestId $ MM.postsPosts posts
            if oldestId == root then Nothing else Just (oldestId, MM.postCreateAt post)

threadPageMessages :: TeamId -> MM.Posts -> MH Messages
threadPageMessages tId posts = do
    msgs <- messagesFromPosts (Just tId) posts
    scheduleUserFetches $ map UserFetchById $
        [author | pId <- toList (MM.postsOrder posts)
                , Just post <- [HM.lookup pId $ MM.postsPosts posts]
                , author <- maybeToList $ MM.postUserId post]
    return msgs

loadOlderThreadReplies :: TeamId -> MH ()
loadOlderThreadReplies tId = do
    current <- use (csTeam(tId).tsThreadPager)
    thread <- use (maybeThreadInterface tId)
    case (current, thread) of
        (Just pager, Just ti) | Just cursor <- threadOlderCursor pager, not (threadPageLoading pager) -> do
            let !root = ti^.miRootPostId
                !channel = ti^.miChannelId
                !window = threadInstance pager
            csTeam(tId).tsThreadPager .= Just pager { threadPageLoading = True }
            doAsyncMM Preempt (try . MM.mmGetThreadPage root threadPageSize (Just cursor)) $
                \result -> Just $ Work "loadOlderThreadReplies" $ do
                    active <- join <$> preuse (csTeams.ix(tId).tsThreadPager)
                    forM_ active $ \now -> when (threadInstance now == window) $
                        case result of
                            Left err -> do
                                csTeam(tId).tsThreadPager .= Just now
                                    { threadPageLoading = False, threadJumpTarget = Nothing }
                                threadLoadError "Could not load older replies: " err
                            Right page -> do
                                let (posts, older) = prepareThreadPage root channel (Just cursor) page
                                msgs <- threadPageMessages tId posts
                                let addPage existing = foldl' (flip addMessage) existing msgs
                                modifyThreadMessages tId channel addPage
                                csTeam(tId).tsThreadPager .= Just now
                                    { threadPageLoading = False, threadOlderCursor = older }
                                invalidateChannelRenderingCache channel
                                forM_ (threadJumpTarget now) $ selectThreadPost tId
        _ -> return ()

-- Search and permalinks can point at replies beyond the initial page.
selectThreadPost :: TeamId -> PostId -> MH ()
selectThreadPost tId pId = do
    let mId = MessagePostId pId
    msgs <- preuse (maybeThreadInterface(tId)._Just.miMessages)
    if isJust (msgs >>= findMessage mId)
        then do
            csTeam(tId).tsThreadPager._Just %= (\pager -> pager { threadJumpTarget = Nothing })
            beginMessageSelect (unsafeThreadInterface tId)
            unsafeThreadInterface(tId).miMessageSelect .= MessageSelectState (Just mId)
        else do
            pager <- use (csTeam(tId).tsThreadPager)
            case pager of
                Just p | isJust (threadOlderCursor p) -> do
                    csTeam(tId).tsThreadPager .= Just p { threadJumpTarget = Just pId }
                    loadOlderThreadReplies tId
                _ -> do
                    csTeam(tId).tsThreadPager._Just %= (\p -> p { threadJumpTarget = Nothing })
                    mhError $ GenericError "The linked reply is no longer available."

threadLoadError :: Text -> SomeException -> MH ()
threadLoadError prefix err = mhError $ GenericError $ prefix <> T.pack (show err)

releaseThreadRendering :: TeamId -> MH ()
releaseThreadRendering tId = do
    thread <- use (maybeThreadInterface tId)
    forM_ thread $ \ti -> do
        forM_ (ti^.miMessages) $ \msg ->
            forM_ (messagePostId msg) invalidateMessageRenderingCacheByPostId
        invalidateChannelRenderingCache (ti^.miChannelId)

closeThreadWindow :: TeamId -> MH ()
closeThreadWindow tId = do
    releaseThreadRendering tId
    csTeam(tId).tsThreadBrowserReturn .= Nothing
    csTeam(tId).tsThreadInterface .= Nothing
    csTeam(tId).tsThreadOpenRequest .= Nothing
    csTeam(tId).tsThreadPager .= Nothing
    csTeam(tId).tsMessageInterfaceFocus .= FocusCurrentChannel
    mcId <- use (csCurrentChannelId(tId))
    forM_ mcId invalidateChannelRenderingCache
