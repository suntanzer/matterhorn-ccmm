module Matterhorn.State.ChannelThreads
  ( cacheChannelThreadPage
  , ReplyEvent(..)
  , updateChannelThreadReply
  , clearChannelThreadUnread
  )
where

import           Prelude ()
import           Matterhorn.Prelude

import qualified Data.HashMap.Strict as HM
import qualified Data.Set as Set
import qualified Data.Text as T
import           Lens.Micro.Platform ( (.=), (%=), at )
import qualified Network.Mattermost.Endpoints as MM
import           Network.Mattermost.Types

import           Matterhorn.CollapsedThreads
import           Matterhorn.State.Common ( AsyncPriority(Normal), doAsyncMM, invalidateChannelRenderingCache )
import           Matterhorn.Topics
import           Matterhorn.Types
import           Matterhorn.Types.Common ( sanitizeUserText )

data ReplyEvent = ReplyPosted | ReplyEditedOnServer | ReplyDeletedOnServer

cacheChannelThreadPage :: ChannelId -> Integer -> Posts -> MH ()
cacheChannelThreadPage cId revision posts = do
    let roots = [ p | pId <- toList (postsOrder posts)
                    , Just p <- [HM.lookup pId (postsPosts posts)]
                    , isNothing (postRootId p)
                    , not (isSystemPost p)
                    ]
        update p preview = updateSummary
            cId (postId p) ((<= revision) . summaryRevision)
            (applyThreadSnapshot (postReplyCount p) (lastReplyTime p) preview)
        needsPreview p = postReplyCount p /= Just 0
    forM_ roots $ \p -> update p Nothing
    let withReplies = filter needsPreview roots
    unless (null withReplies) $
        doAsyncMM Normal (fetchThreadPreviews $ map postId withReplies) $ \previews ->
            Just $ Work "cacheChannelThreadPreviews" $ do
                forM_ withReplies $ \p ->
                    forM_ (HM.lookup (postId p) previews) $ \preview -> update p (Just preview)
                fetchPreviewAuthors previews

updateChannelThreadReply :: ReplyEvent -> Post -> MH ()
updateChannelThreadReply event post = forM_ (postRootId post) $ \root -> do
    collapsed <- flip channelShowsCollapsedThreads (postChannelId post) <$> use id
    when (collapsed && not (isSystemPost post)) $ do
        csChannelThreadRevision %= (+ 1)
        revision <- use csChannelThreadRevision
        st <- use id
        let cId = postChannelId post
            reply = ThreadPreview root (postId post) (postUserId post)
                        (T.unwords $ T.words $ sanitizeUserText $ postMessage post)
                        (toInteger $ timeToServer $ postCreateAt post)
            threadVisible = do
                tId <- st^.csCurrentTeamId
                ti <- st^.csTeam(tId).tsThreadInterface
                return $ ti^.miRootPostId == root
            markUnread = postUserId post /= Just (myUserId st) && threadVisible /= Just True
            change = case event of
                ReplyPosted -> ReplyAdded reply
                ReplyEditedOnServer -> ReplyEdited reply
                ReplyDeletedOnServer -> ReplyDeleted (postId post)
        updateSummary cId root (const True) $ \summary ->
            (applyReplyChange change summary)
                { summaryRevision = revision
                , summaryUnreadOverride = case event of
                    ReplyPosted | markUnread -> Just True
                    _ -> summaryUnreadOverride summary
                }
        doAsyncMM Normal (fetchSnapshot root) $ \(roots, previews) ->
            Just $ Work "refreshChannelThreadReply" $ do
                let snapshot = listToMaybe roots
                updateSummary cId root ((== revision) . summaryRevision) $
                    applyThreadSnapshot (snapshot >>= postReplyCount) (snapshot >>= lastReplyTime)
                                        (HM.lookup root previews)
                fetchPreviewAuthors previews
    where
        fetchSnapshot root session = do
            roots <- MM.mmGetPostsByIds [root] session
            previews <- if any ((== Just 0) . postReplyCount) roots
                        then return HM.empty
                        else fetchThreadPreviews [root] session
            return (roots, previews)

clearChannelThreadUnread :: ChannelId -> PostId -> MH ()
clearChannelThreadUnread cId pId =
    updateSummary cId pId (const True) $ \summary ->
        summary { summaryUnreadOverride = Just False }

updateSummary :: ChannelId -> PostId -> (ThreadSummary -> Bool)
              -> (ThreadSummary -> ThreadSummary) -> MH ()
updateSummary cId pId eligible update = do
    previous <- fromMaybe emptyThreadSummary <$> use (csChannelThreadSummaries.at pId)
    let next = update previous
    when (eligible previous && next /= previous) $ do
        csChannelThreadSummaries.at pId .= Just next
        invalidateChannelRenderingCache cId

fetchPreviewAuthors :: HashMap PostId ThreadPreview -> MH ()
fetchPreviewAuthors =
    scheduleUserFetches . map UserFetchById . Set.toList . Set.fromList . catMaybes . map previewUser . HM.elems

lastReplyTime :: Post -> Maybe Integer
lastReplyTime post = do
    millis <- timeToServer <$> postLastReplyAt post
    if millis > 0 then Just (toInteger millis) else Nothing
