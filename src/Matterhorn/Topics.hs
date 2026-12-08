module Matterhorn.Topics
  ( TopicNode(..)
  , TopicAssignment(..)
  , TopicsResponse(..)
  , TopicSelection(..)
  , TopicBrowser(..)
  , TopicData(..)
  , ThreadRow(..)
  , TopicSummary(..)
  , topicPlacement
  , topicSummaries
  , visibleTopics
  , browserRows
  , browserFilters
  , selectedThread
  , followedThreads
  , loadTopicData
  , ThreadPreview(..)
  , fetchThreadPreviews
  )
where

import           Prelude ()
import           Matterhorn.Prelude

import           Control.Exception ( Handler(..), catches )
import           Data.Aeson ( FromJSON(..), withObject, object, (.:), (.:?), (.!=), (.=) )
import qualified Data.HashMap.Strict as HM
import           Data.List ( sortOn )
import           Data.Ord ( Down(..) )
import qualified Data.Set as S
import qualified Data.Text as T

import           Network.Mattermost.Endpoints ( mmGetFollowedThreads, mmGetPluginJSON
                                              , mmGetPostsByIds, mmPostPluginJSON )
import           Network.Mattermost.Exceptions
import           Network.Mattermost.Types ( ChannelId, Post(..), PostId, Session, TeamId, UserId
                                          , timeToServer, unsafeUserText )


data TopicNode = TopicNode
    { topicName :: Text
    , topicChildren :: [Text]
    } deriving (Eq, Show)

data TopicAssignment = TopicAssignment
    { topicPrimary :: Text
    , topicExtra :: [Text]
    } deriving (Eq, Show)

data TopicsResponse = TopicsResponse
    { topicTree :: [TopicNode]
    , topicAssignments :: HashMap PostId TopicAssignment
    } deriving (Eq, Show)

data TopicSelection = AllThreads | Topic Text
    deriving (Eq, Ord, Show)

data TopicBrowser = TopicBrowser
    { browserSelection :: TopicSelection
    , browserSubtopic :: Maybe Text
    , browserCursor :: Maybe PostId
    , browserPicker :: Maybe Int
    , browserOpening :: Maybe PostId
    } deriving (Eq)

data TopicData = TopicData
    { topics :: TopicsResponse
    , topicThreads :: !(HashMap PostId ThreadRow)
    , teamFollows :: !(HashMap TeamId (S.Set PostId))
    , topicRequestError :: Maybe Text
    }

data ThreadRow = ThreadRow
    { rowId :: !PostId
    , rowChannel :: !ChannelId
    , rowChannelLabel :: !Text
    , rowAuthor :: !(Maybe UserId)
    , rowTitle :: !Text
    , rowActivity :: !Integer
    , rowReplies :: !Int
    , rowUnread :: !Bool
    , rowPreview :: !Text
    , rowSubtopic :: Maybe Text
    , rowRelated :: Bool
    }

data TopicSummary = TopicSummary
    { summaryName :: Text
    , summaryCount :: Int
    , summaryUnread :: Int
    , summaryChildren :: [(Text, Int)]
    } deriving (Eq, Show)

instance FromJSON TopicNode where
    parseJSON = withObject "topic" $ \o ->
        TopicNode <$> o .: "name" <*> (o .:? "children" .!= [])

instance FromJSON TopicAssignment where
    parseJSON = withObject "topic assignment" $ \o ->
        TopicAssignment <$> o .: "primary" <*> (o .:? "extra" .!= [])

instance FromJSON TopicsResponse where
    parseJSON = withObject "topic response" $ \o ->
        TopicsResponse <$> (o .:? "tree" .!= []) <*> (o .:? "assignments" .!= HM.empty)

-- A primary placement wins within its top-level topic. Each extra topic
-- contributes at most one placement per other top-level topic.
topicPlacement :: Text -> TopicAssignment -> Maybe (Maybe Text, Bool)
topicPlacement name assignment =
    listToMaybe [ (sub, related)
                | (path, related) <- (topicPrimary assignment, False) :
                                      map (\extra -> (extra, True)) (topicExtra assignment)
                , let (top, suffix) = T.breakOn "/" path
                      sub = if T.null suffix then Nothing else Just (T.drop 1 suffix)
                , name == top
                ]

topicSummaries :: TopicData -> [TopicSummary]
topicSummaries dat = map summarize $ topicTree $ topics dat
    where
        summarize node = TopicSummary (topicName node) (length rows) (length $ filter rowUnread rows)
            [ (child, fromMaybe 0 $ HM.lookup child counts) | child <- topicChildren node ]
            where
                rows = rowsForTopic (topicName node) dat
                counts = HM.fromListWith (+) [(child, 1) | row <- rows, child <- maybeToList $ rowSubtopic row]

visibleTopics :: Bool -> Maybe TopicSelection -> TopicData -> [TopicSummary]
visibleTopics collapsed selected =
    filter (\s -> not collapsed || summaryUnread s > 0 || selected == Just (Topic $ summaryName s))
    . topicSummaries

rowsForTopic :: Text -> TopicData -> [ThreadRow]
rowsForTopic name dat =
    [ row { rowSubtopic = sub, rowRelated = related }
    | (pId, assignment) <- HM.toList $ topicAssignments $ topics dat
    , Just (sub, related) <- [topicPlacement name assignment]
    , Just row <- [HM.lookup pId $ topicThreads dat]
    ]

browserRows :: TeamId -> TopicBrowser -> TopicData -> [ThreadRow]
browserRows tId browser dat = sortOn (\r -> (Down $ rowActivity r, rowId r)) $
    case browserSelection browser of
        AllThreads -> mapMaybeRow $ followedThreads tId dat
        Topic name -> case browserSubtopic browser of
            Just sub | any ((== Just sub) . rowSubtopic) topicRows ->
                filter ((== Just sub) . rowSubtopic) topicRows
            _ -> topicRows
            where topicRows = rowsForTopic name dat
    where
        mapMaybeRow ids = [row | pId <- S.toList ids, Just row <- [HM.lookup pId $ topicThreads dat]]

browserFilters :: TopicBrowser -> TopicData -> [(Maybe Text, Int)]
browserFilters browser dat = case browserSelection browser of
    AllThreads -> []
    Topic name -> do
        summary <- maybeToList $ find ((== name) . summaryName) $ topicSummaries dat
        (Nothing, summaryCount summary) :
            [(Just sub, count) | (sub, count) <- summaryChildren summary, count > 0]

selectedThread :: TopicBrowser -> [ThreadRow] -> Maybe ThreadRow
selectedThread browser rows =
    find ((== browserCursor browser) . Just . rowId) rows <|> listToMaybe rows

followedThreads :: TeamId -> TopicData -> S.Set PostId
followedThreads tId = HM.lookupDefault S.empty tId . teamFollows

-- Only the posts returned by the stock, permission-checked API enter the
-- browser. Plugin catalog entries supply activity and counts for those posts.
data RootPost = RootPost PostId ChannelId (Maybe UserId) Text Integer
data Followed = Followed PostId (Maybe RootPost) Int Integer Bool
data CatalogEntry = CatalogEntry PostId Text Int Integer
data ThreadPreview = ThreadPreview
    { previewThread :: !PostId
    , previewPost :: !PostId
    , previewUser :: !(Maybe UserId)
    , previewMessage :: !Text
    , previewTime :: !Integer
    } deriving (Eq, Show)

instance FromJSON RootPost where
    parseJSON = withObject "thread root post" $ \o ->
        RootPost <$> o .: "id" <*> o .: "channel_id" <*> o .:? "user_id"
                 <*> o .: "message" <*> o .: "create_at"

instance FromJSON Followed where
    parseJSON = withObject "followed thread" $ \o ->
        Followed <$> o .: "id" <*> o .:? "post" <*> o .: "reply_count"
                 <*> o .: "last_reply_at" <*> ((||) <$> unread o "unread_replies" <*> unread o "unread_mentions")
        where unread o key = (> (0 :: Int)) <$> (o .:? key .!= 0)

instance FromJSON CatalogEntry where
    parseJSON = withObject "thread catalog entry" $ \o ->
        CatalogEntry <$> o .: "thread_id" <*> o .: "channel" <*> o .: "reply_count" <*> o .: "last_reply_at"

instance FromJSON ThreadPreview where
    parseJSON = withObject "latest reply" $ \o ->
        ThreadPreview <$> o .: "thread_id" <*> o .: "post_id" <*> o .:? "user_id"
                      <*> (T.unwords . T.words <$> o .: "message") <*> o .: "create_at"

newtype FollowedResponse = FollowedResponse [Followed]
newtype CatalogResponse = CatalogResponse [CatalogEntry]
newtype PreviewsResponse = PreviewsResponse [ThreadPreview]

instance FromJSON FollowedResponse where
    parseJSON = withObject "followed threads" $ \o -> FollowedResponse <$> (o .:? "threads" .!= [])

instance FromJSON CatalogResponse where
    parseJSON = withObject "thread catalog" $ \o -> CatalogResponse <$> (o .:? "threads" .!= [])

instance FromJSON PreviewsResponse where
    parseJSON = withObject "thread previews" $ \o -> PreviewsResponse <$> (o .:? "previews" .!= [])

loadTopicData :: [TeamId] -> (Text -> Text) -> Session -> IO TopicData
loadTopicData teams titleOf session = do
    topicResult <- optionalRequest $ mmGetPluginJSON plugin "/api/v1/topics" [] session
    let topicInfo = either (const $ TopicsResponse [] HM.empty) id topicResult
    follows <- forM teams $ \tId -> do
        entries <- fetchFollowed tId Nothing
        return (tId, entries)
    let allFollows = concatMap snd follows
        followed = HM.fromList [(pId, thread) | thread@(Followed pId _ _ _ _) <- allFollows]
        followedPosts = [root | Followed _ (Just root) _ _ _ <- HM.elems followed]
        knownIds = S.fromList $ map rootId followedPosts
        missing = filter (`S.notMember` knownIds) $
            S.toList $ S.fromList (HM.keys followed <> HM.keys (topicAssignments topicInfo))
    extraPosts <- concat <$> forM (chunks 200 missing) (\ids -> mmGetPostsByIds ids session)
    let roots = followedPosts <> map rootFromPost extraPosts
    catalog <- if null (topicTree topicInfo)
        then pure []
        else do
            result <- optionalRequest $ mmPostPluginJSON plugin "/api/v1/thread-search"
                (object ["catalog" .= True]) session
            return $ either (const []) (\(CatalogResponse xs) -> xs) result
    byPreview <- fetchThreadPreviews (map rootId roots) session
    let byCatalog = HM.fromList [(pId, (label, replies, at)) | CatalogEntry pId label replies at <- catalog]
        makeRow (RootPost pId cId author message created) =
            ThreadRow pId cId channel author (T.copy $ titleOf message) (maximum [created, catalogAt, followAt, previewAt])
                (if followAt >= catalogAt then followReplies else catalogReplies) unread
                preview Nothing False
            where
                (channel, catalogReplies, catalogAt) = HM.lookupDefault ("", 0, 0) pId byCatalog
                (preview, previewAt) = maybe ("", 0) (\p -> (previewMessage p, previewTime p)) $ HM.lookup pId byPreview
                (followReplies, followAt, unread) = case HM.lookup pId followed of
                    Nothing -> (0, 0, False)
                    Just (Followed _ _ replies at isUnread) -> (replies, at, isUnread)
    -- Materialize the row fields on the worker so the UI retains the
    -- titles and previews, without deferred lookups into the raw payloads.
    return $! TopicData topicInfo (HM.fromList [(rootId root, makeRow root) | root <- roots])
        (HM.fromList [(tId, S.fromList [pId | Followed pId _ _ _ _ <- entries]) | (tId, entries) <- follows])
        (either Just (const Nothing) topicResult)
    where
        rootId (RootPost pId _ _ _ _) = pId
        rootFromPost post = RootPost (postId post) (postChannelId post) (postUserId post)
            (unsafeUserText $ postMessage post) (toInteger $ timeToServer $ postCreateAt post)
        fetchFollowed tId cursor = do
            let pageSize = 100
            FollowedResponse page <- mmGetFollowedThreads tId pageSize cursor session
            case reverse page of
                Followed lastId _ _ _ _ : _ | length page == pageSize && cursor /= Just lastId ->
                    (page <>) <$> fetchFollowed tId (Just lastId)
                _ -> return page

plugin :: String
plugin = "com.custom.thread-topic"

fetchThreadPreviews :: [PostId] -> Session -> IO (HashMap PostId ThreadPreview)
fetchThreadPreviews roots session = do
    previews <- fmap concat $ forM (chunks 200 roots) $ \ids -> do
        result <- optionalRequest $ mmPostPluginJSON plugin "/api/v1/thread-previews"
            (object ["thread_ids" .= ids]) session
        return $ either (const []) (\(PreviewsResponse xs) -> xs) result
    return $ HM.fromList [(previewThread p, p) | p <- previews]

chunks :: Int -> [a] -> [[a]]
chunks _ [] = []
chunks size items =
    let (batch, rest) = splitAt size items
    in batch : chunks size rest

optionalRequest :: forall a. IO a -> IO (Either Text a)
optionalRequest action = (Right <$> action) `catches`
    [ Handler (failure :: HTTPResponseException -> IO (Either Text a))
    , Handler (failure :: MattermostError -> IO (Either Text a))
    , Handler (failure :: ContentTypeException -> IO (Either Text a))
    , Handler (failure :: JSONDecodeException -> IO (Either Text a))
    ]
    where
        failure :: Show e => e -> IO (Either Text a)
        failure = return . Left . T.pack . show
