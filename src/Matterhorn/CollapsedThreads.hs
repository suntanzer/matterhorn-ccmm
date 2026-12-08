module Matterhorn.CollapsedThreads
  ( collapsedChannelMessages
  , channelThreadRoot
  , isSystemPost
  , ThreadSummary(..)
  , emptyThreadSummary
  , ReplyChange(..)
  , applyReplyChange
  , applyThreadSnapshot
  , ReplySummary(..)
  , replySummary
  )
where

import           Prelude ()
import           Matterhorn.Prelude

import qualified Data.Text as T
import           Network.Mattermost.Types ( Post(..), PostType(..), PostId, UserId )

import           Matterhorn.Topics ( ThreadPreview(..), ThreadRow(..) )
import           Matterhorn.Types.Messages

-- Keep local notices, scrollback gaps, and system posts that have no parent.
collapsedChannelMessages :: Messages -> Messages
collapsedChannelMessages = filterMessages ((== NotAReply) . _mInReplyToMsg)

channelThreadRoot :: Message -> Bool
channelThreadRoot m =
    _mInReplyToMsg m == NotAReply && not (_mDeleted m) && isReplyable m &&
    not (maybe False isSystemPost (_mOriginalPost m))

isSystemPost :: Post -> Bool
isSystemPost post = case postType post of
    PostTypeUnknown typ -> "system_" `T.isPrefixOf` typ
    _ -> True

data ThreadSummary = ThreadSummary
    { summaryReplyCount :: !(Maybe Int)
    , summaryLastReply :: !Integer
    , summaryLatest :: !(Maybe ThreadPreview)
    , summaryUnreadOverride :: !(Maybe Bool)
    , summaryRevision :: !Integer
    } deriving (Eq, Show)

emptyThreadSummary :: ThreadSummary
emptyThreadSummary = ThreadSummary Nothing 0 Nothing Nothing 0

data ReplyChange
    = ReplyAdded ThreadPreview
    | ReplyEdited ThreadPreview
    | ReplyDeleted PostId

-- Apply a WebSocket update while the authoritative count and preview are
-- being fetched. The caller discards duplicate adds/deletes.
applyReplyChange :: ReplyChange -> ThreadSummary -> ThreadSummary
applyReplyChange change summary =
    case change of
        ReplyAdded reply ->
            summary { summaryReplyCount = (+ 1) <$> summaryReplyCount summary
                    , summaryLatest = latest reply
                    , summaryLastReply = max (summaryLastReply summary) (previewTime reply)
                    }
        ReplyEdited reply -> summary { summaryLatest = latest reply }
        ReplyDeleted pId ->
            summary { summaryReplyCount = (max 0 . subtract 1) <$> summaryReplyCount summary
                    , summaryLatest = if deletedLatest then Nothing else summaryLatest summary
                    , summaryLastReply = if deletedLatest then 0 else summaryLastReply summary
                    }
            where deletedLatest = maybe True ((== pId) . previewPost) (summaryLatest summary)
    where
        latest reply
            | previewTime reply < max (summaryLastReply summary) (maybe 0 previewTime $ summaryLatest summary) =
                summaryLatest summary
            | otherwise = Just reply

applyThreadSnapshot :: Maybe Int -> Maybe Integer -> Maybe ThreadPreview -> ThreadSummary -> ThreadSummary
applyThreadSnapshot count activity preview summary =
    summary { summaryReplyCount = count <|> summaryReplyCount summary
            , summaryLastReply = if count == Just 0 then 0 else fromMaybe (summaryLastReply summary) activity
            , summaryLatest = if count == Just 0 then Nothing else preview <|> summaryLatest summary
            }

data ReplySummary = ReplySummary
    { replyCount :: Int
    , replyTime :: Integer
    , replyAuthor :: Maybe UserId
    , replyText :: Text
    , replyUnread :: Bool
    } deriving (Eq, Show)

replySummary :: Maybe ThreadRow -> ThreadSummary -> ReplySummary
replySummary row summary =
    ReplySummary count activity (preview >>= previewUser) message unread
    where
        preview = summaryLatest summary
        count = fromMaybe (max (maybe 0 rowReplies row) (if isJust preview then 1 else 0))
                    (summaryReplyCount summary)
        activity = maximum [summaryLastReply summary, maybe 0 previewTime preview, fallback rowActivity 0]
        message = maybe (fallback rowPreview T.empty) previewMessage preview
        unread = fromMaybe (maybe False rowUnread row) (summaryUnreadOverride summary)
        -- A followed/catalog row can predate a live edit or deletion.
        fallback field initial
            | summaryRevision summary == 0 = maybe initial field row
            | otherwise = initial
