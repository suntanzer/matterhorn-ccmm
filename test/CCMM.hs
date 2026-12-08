module CCMM ( ccmmTests ) where

import qualified Brick as B
import qualified Brick.Widgets.Border as B
import qualified Brick.Widgets.List as B
import           Control.Monad ( forM_ )
import qualified Data.Aeson as A
import           Data.Aeson ( (.=) )
import           Data.Foldable ( toList )
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text.Lazy as TL
import qualified Data.HashMap.Strict as HM
import qualified Data.Set as S
import qualified Data.Text as T
import           Data.Time.Calendar ( fromGregorian )
import           Data.Time.Clock ( UTCTime(..) )
import           Data.Text.Encoding ( decodeUtf8, encodeUtf8 )
import qualified Graphics.Vty as V
import           Graphics.Vty.PictureToSpans ( displayOpsForPic )
import           Graphics.Vty.Span ( SpanOp(TextSpan), textSpanText )
import           Network.Mattermost.Types ( ChannelId(..), Id(..), Post(..), PostId(..), Posts(..), ServerTime(..), TeamId(..), ThreadPage(..), UserId(..), timeFromServer )
import           Network.Mattermost.WebSocket
import           Test.Tasty
import           Test.Tasty.HUnit

import           Matterhorn.CollapsedThreads
import           Matterhorn.Types.Channels ( NewMessageIndicator(NewPostsStartingAt) )
import           Matterhorn.Types.Messages
import           Matterhorn.Types.Posts ( ClientMessageType(..), ClientPostType(..) )
import           Matterhorn.Types.Core ( ChannelListGroupLabel(..), MessageId(..), Name(..), channelListGroupNames, isDingTalkChannelName )
import           Matterhorn.Types.EditState ( AutocompletionType(ACUsers), AutocompleteState(..) )
import           Matterhorn.ThreadStatus
import           Matterhorn.State.ThreadWindow ( prepareThreadPage )
import           Matterhorn.Draw.Autocomplete ( withAutocomplete )
import           Matterhorn.Draw.Util ( ellipsize, fitText, insertMessageTransitions )
import           Matterhorn.TimeUtils ( justBefore, utcTimezone )
import           Matterhorn.Topics
import           Matterhorn.Draw.RichText ( fitColumnWidths )
import           Matterhorn.Draw.RichText.Wrap ( breakText )
import           Matterhorn.Types.RichText ( Block(Para), Inline(EUser), TeamBaseURL(..), TeamURLName(..), getPermalink, parseMarkdown, unBlocks, unInlines )
import           Network.Mattermost.Types ( ServerBaseURL(..) )

ccmmTests :: TestTree
ccmmTests = testGroup "CCMM"
    [ testCase "post and thread links are recognised" $ do
        let base = TeamBaseURL (TeamURLName "fly") (ServerBaseURL "https://mm.example.com/")
            pid = "pie67x4ppjnhun9mbd9my56rry"
            hit = Just (TeamURLName "fly", PI $ Id pid)
        getPermalink base ("https://mm.example.com/fly/pl/" <> pid) @?= hit
        getPermalink base ("https://mm.example.com/fly/threads/" <> pid <> "?x=1") @?= hit
        getPermalink base ("https://mm.example.com/other/pl/" <> pid) @?= Nothing
        getPermalink base "https://mm.example.com/fly/pl/not-a-post-id" @?= Nothing
    , testCase "thread paging uses the oldest reply, even with repeated timestamps" $ do
        let channel = CI $ Id "channel"
            newer = PI $ Id "newer"
            older = PI $ Id "older"
            oldest = PI $ Id "oldest"
            replyAt = 1700000001000
            wirePost pid parent at = A.object
                [ "id" .= pid, "channel_id" .= channel, "user_id" .= ("author" :: T.Text)
                , "root_id" .= parent, "message" .= ("text" :: T.Text), "type" .= ("" :: T.Text)
                , "props" .= A.object [], "hashtags" .= ("" :: T.Text)
                , "create_at" .= at, "update_at" .= at, "edit_at" .= (0 :: Int)
                ]
            wire next order = A.encode $ A.object
                [ "has_next" .= next, "order" .= order
                , "posts" .= HM.fromList [(root, wirePost root ("" :: T.Text) (replyAt - 1000))
                                         , (newer, wirePost newer ("root" :: T.Text) replyAt)
                                         , (older, wirePost older ("root" :: T.Text) replyAt)
                                         , (oldest, wirePost oldest ("root" :: T.Text) replyAt)] ]
        first <- decode $ wire True [root, newer, older]
        let (initial, cursor) = prepareThreadPage root channel Nothing first
        toList (postsOrder initial) @?= [root, newer, older]
        cursor @?= Just (older, timeFromServer replyAt)
        next <- decode $ wire False [root, older, oldest]
        let (page, nextCursor) = prepareThreadPage root channel cursor next
        toList (postsOrder page) @?= [oldest]
        nextCursor @?= Nothing
    , testCase "unpaginated thread responses have no continuation" $ do
        page <- decode "{\"order\":[],\"posts\":{}}"
        threadPageHasNext page @?= False
    , testCase "a username with a dot parses (no crash)" $
        let inlines = [ i | Para is <- toList (unBlocks (parseMarkdown Nothing "hi @john.doe ok")), i <- toList (unInlines is) ]
        in assertBool (show inlines) (EUser "john.doe" `elem` inlines)
    , testCase "Chinese text breaks between characters" $
        -- 8 columns = four CJK characters
        breakText 8 "根据规范第五条回复" @?= Just ("根据规范", "第五条回复")
    , testCase "a line never starts with closing punctuation" $
        -- 到 would end the line before ，, so it moves down with it
        breakText 8 "我们收到，消息" @?= Just ("我们收", "到，消息")
    , testCase "Latin words are not broken when no CJK is next to them" $
        breakText 8 "Mattermost" @?= Nothing
    , testCase "break between Latin and CJK" $
        breakText 11 "Mattermost配置文件" @?= Just ("Mattermost", "配置文件")
    , testCase "table columns keep natural widths when they fit" $
        fitColumnWidths 60 [10, 20, 25] @?= [10, 20, 25]
    , testCase "wide table columns share the remaining width" $
        -- budget 60: the 8-wide column keeps 8, the two wide ones get 26 each
        fitColumnWidths 60 [8, 70, 120] @?= [8, 26, 26]
    , testCase "fitted table never exceeds its budget" $
        forM_ [[5, 300, 40, 90], [100, 100, 100], [3, 3, 200]] $ \ns ->
            assertBool (show ns) (sum (fitColumnWidths 80 ns) <= 80)
    , testCase "dt- channels belong to the DingTalk sidebar group" $ do
        assertBool "dt- prefix" (isDingTalkChannelName "dt-3f9a2c")
        assertBool "other names" (not (any isDingTalkChannelName ["town-square", "dtx", "my-dt-chat"]))
        lookup "dingtalk" channelListGroupNames @?= Just ChannelGroupDingTalk
    , testCase "status from a plugin WebSocket event" $ do
        let wire = A.encode $ A.object
                [ "event" .= threadStatusEvent
                , "data" .= A.object ["status" .= decodeUtf8 (BL.toStrict running)]
                , "broadcast" .= A.object ["channel_id" .= ("channel" :: T.Text)]
                , "seq" .= (42 :: Int)
                ]
        event <- decode wire
        weEvent event @?= WMUnknownEvent threadStatusEvent
        wepStatus (weData event) @?= Just (decodeUtf8 $ BL.toStrict running)
        status <- decode running
        let states = updateBridgeStatus 240000 240000 status mempty
        describeThreadStatus utcTimezone 240000 root states @?= "⚙ 运行中 · 3 分钟 · Bash: make"
        assertBool "active at TTL boundary" $ threadIsRunning 330000 root states
        describeThreadStatus utcTimezone 330001 root states @?= ""
    , testCase "GET does not renew an expired snapshot" $ do
        StatusResponse [status] serverNow <- decode $
            "{\"statuses\":[" <> running <> "],\"server_time\":340000}"
        let states = updateBridgeStatus 200000 serverNow status mempty
        assertBool "expired on arrival despite clock skew" $ not $ threadIsRunning 200000 root states
    , testCase "newer snapshots win and explicit nulls clear running" $ do
        old <- decode running
        latest <- decode $ record 241000
            "{\"active\":null,\"queued\":null,\"last\":{\"state\":\"completed\",\"at\":241000}}"
        let states = updateBridgeStatus 241001 240000 old $
                     updateBridgeStatus 241000 241000 latest mempty
        describeThreadStatus utcTimezone 241001 root states @?= "✓ 已回复 · 刚刚"
    , testCase "waiting stays visible and queue follows the Chinese translation" $ do
        waiting <- decode $ record 240000
            "{\"active\":{\"state\":\"waiting_approval\",\"waiting_since\":240000}}"
        queue <- decode $ record 240000
            "{\"queued\":{\"count\":2,\"position\":3,\"reason\":\"slots_full\"}}"
        let describe now status = describeThreadStatus utcTimezone now root $
                                    updateBridgeStatus 240000 240000 status mempty
        describe 400000 waiting @?= "❓ codex 等你回答"
        describe 240000 queue @?= "⏳ 排队中 · 第 3 位"
    , testCase "unknown WebSocket event tolerates incompatible fields" $ do
        event <- decode "{\"event\":\"thread_updated\",\"data\":{\"post\":\"{\",\"status\":{}},\"broadcast\":null,\"seq\":4}"
        weEvent event @?= WMUnknownEvent "thread_updated"
        assertBool "bad embedded post was ignored" $ wepPost (weData event) == Nothing
        weSeq event @?= 4
    , testCase "Go topic response and primary/related placements" $ do
        response <- decode $ BL.fromStrict $ encodeUtf8
            "{\"tree\":[{\"name\":\"SMG管理\",\"children\":[\"Yim审批\"],\"note\":\"费用\"},{\"name\":\"运维\",\"children\":null}],\"assignments\":{\"root\":{\"thread_id\":\"root\",\"primary\":\"SMG管理/Yim审批\",\"extra\":[\"SMG管理/其他\",\"运维\"],\"by\":\"manual\",\"at\":1700000000000},\"other\":{\"thread_id\":\"other\",\"primary\":\"运维\",\"by\":\"kimi\",\"at\":1700000001000}}}"
        topicTree response @?= [TopicNode "SMG管理" ["Yim审批"], TopicNode "运维" []]
        assignment <- maybe (fail "missing assignment") pure $ HM.lookup root $ topicAssignments response
        topicPlacement "SMG管理" assignment @?= Just (Just "Yim审批", False)
        topicPlacement "运维" assignment @?= Just (Nothing, True)
        (topicExtra <$> HM.lookup (PI $ Id "other") (topicAssignments response)) @?= Just []
    , testCase "topic counts, unread collapse, and newest-first filtering" $ do
        let other = PI $ Id "other"
            team = TI $ Id "team"
            assigned = TopicsResponse
                [TopicNode "管理" ["审批", "空"], TopicNode "运维" [], TopicNode "其他" []] $
                HM.fromList [(root, TopicAssignment "管理/审批" ["运维"]), (other, TopicAssignment "运维" ["管理/审批"])]
            row pId at unread = ThreadRow pId (CI $ Id "channel") "channel" Nothing "话题" at 1 unread "" Nothing False
            dat = TopicData assigned (HM.fromList [(root, row root 200 False), (other, row other 300 True)])
                (HM.singleton team $ S.singleton root) Nothing
            browser = TopicBrowser (Topic "管理") Nothing Nothing Nothing Nothing
        map summaryName (visibleTopics True Nothing dat) @?= ["管理", "运维"]
        browserFilters browser dat @?= [(Nothing, 2), (Just "审批", 2)]
        map (\r -> (rowId r, rowRelated r)) (browserRows team browser dat) @?= [(other, True), (root, False)]
        map rowId (browserRows team (browser { browserSelection = AllThreads }) dat) @?= [root]
    , testCase "collapsed channels keep roots, system posts and gaps" $ do
        let message label kind at = newMessageOfType label kind (timeFromServer at)
            withId label kind at = (message label kind at)
                { _mMessageId = Just $ MessagePostId $ PI $ Id label }
            rootPost = withId "root" (CP NormalPost) 100
            reply = (withId "reply" (CP NormalPost) 200) { _mInReplyToMsg = InReplyTo root }
            system = withId "system" (CP Join) 300
            gap = message "gap" (C UnknownGapBefore) 50
            timeline = foldr addMessage noMessages [rootPost, reply, system, gap]
        toList (collapsedChannelMessages timeline) @?= [gap, rootPost, system]
        map channelThreadRoot [rootPost, reply, system, gap, rootPost { _mDeleted = True }]
            @?= [True, False, False, False, False]
    , testCase "collapsed dates require visible posts" $ do
        let onDay d = ServerTime $ UTCTime (fromGregorian 2026 5 d) 3600
            post kind label d = (newMessageOfType label (CP kind) (onDay d))
                { _mMessageId = Just $ MessagePostId $ PI $ Id label }
            hiddenReply = (post NormalPost "reply" 14) { _mInReplyToMsg = InReplyTo root }
            gap = newMessageOfType "Load more" (C UnknownGapAfter) (onDay 15)
            deleted = (post NormalPost "deleted" 18) { _mDeleted = True }
            notice = newMessageOfType "Local notice" (C Informative) (onDay 19)
            timeline = foldr addMessage noMessages
                [post NormalPost "root" 13, hiddenReply, gap, post NormalPost "later" 16,
                 post Join "system" 17, deleted, notice]
            cutoff = Just $ NewPostsStartingAt (onDay 14)
            mark postsOnly messages = toList $ insertMessageTransitions postsOnly messages cutoff "%F" utcTimezone
            dates messages = [_mMarkdownSource m | m <- messages, _mType m == C DateTransition]
            collapsed = mark True (collapsedChannelMessages timeline)
        dates collapsed @?= ["2026-05-13", "2026-05-16", "2026-05-17"]
        map _mDate (filter isNewMessagesTransition collapsed) @?= [justBefore $ onDay 14]
        assertBool "gap and notice remain visible" $ gap `elem` collapsed && notice `elem` collapsed
        dates (mark False timeline) @?=
            ["2026-05-13", "2026-05-14", "2026-05-15", "2026-05-16", "2026-05-17", "2026-05-19"]
    , testCase "collapsed root and preview use Mattermost and plugin metadata" $ do
        post <- decode "{\"id\":\"root\",\"channel_id\":\"channel\",\"user_id\":\"jet\",\"root_id\":\"\",\"type\":\"\",\"message\":\"request\",\"props\":{},\"hashtags\":\"\",\"update_at\":500,\"edit_at\":0,\"create_at\":500,\"reply_count\":12,\"last_reply_at\":1000}"
        latest <- decode "{\"thread_id\":\"root\",\"post_id\":\"reply\",\"user_id\":\"bot\",\"message\":\"ready\\n  for review\",\"create_at\":1000}"
        postLastReplyAt post @?= Just (timeFromServer 1000)
        let row = ThreadRow root (CI $ Id "channel") "channel" Nothing "request" 900 10 True "old" Nothing False
            saved = applyThreadSnapshot (postReplyCount post) (Just 1000) (Just latest) emptyThreadSummary
        replySummary (Just row) saved @?= ReplySummary 12 1000 (Just $ UI $ Id "bot") "ready for review" True
        replySummary (Just row) emptyThreadSummary @?= ReplySummary 10 900 Nothing "old" True
    , testCase "live reply edits and deletions reconcile with the server" $ do
        let reply pId at label = ThreadPreview root (PI $ Id pId) Nothing label at
            older = reply "one" 1000 "first"
            latest = reply "two" 2000 "second"
            edited = latest { previewMessage = "edited" }
            baseline = applyThreadSnapshot (Just 4) (Just 1000) (Just older) emptyThreadSummary
            live = applyReplyChange (ReplyAdded latest) baseline
            updated = applyReplyChange (ReplyEdited edited) live
            deleted = applyReplyChange (ReplyDeleted $ previewPost latest) updated
            reconciled = applyThreadSnapshot (Just 4) Nothing (Just older) deleted
        summaryReplyCount live @?= Just 5
        summaryLatest (applyReplyChange (ReplyEdited older) live) @?= Just latest
        summaryLatest updated @?= Just edited
        summaryLatest deleted @?= Nothing
        replySummary Nothing reconciled @?= ReplySummary 4 1000 Nothing "first" False
        replyCount (replySummary Nothing $ applyThreadSnapshot (Just 0) Nothing Nothing reconciled) @?= 0
    , testCase "an idle editor preserves wide characters on its column in a thread card" $ do
        let cId = CI $ Id "channel"
            prompt = "新帖子 > "
            label = if V.safeWctwidth "💬" == 2 then "💬 80" else "💬 152"
            metadata = label <> " 条回复 · aliclaude · 5月7日"
            preview = "Feishu实施已重启成功"
            card = B.clickable (ChannelThreadRoot cId root) $ B.padRight B.Max $ B.vBox
                [ B.txt "[18:42] " B.<+> B.txt "Root post"
                , fitText metadata
                , B.modifyDefAttr (`V.withStyle` V.dim) $ fitText preview
                ]
            noMatches = AutocompleteState "missing" (B.list (MessageInput cId) mempty 1) ACUsers mempty
            display = (166, 16)
        V.safeWctwidth (T.takeWhile (/= '回') metadata) @?= V.safeWctwidth prompt - 1
        V.safeWctwidth "Feishu实" @?= V.safeWctwidth prompt - 1
        forM_ [Nothing, Just noMatches] $ \completion -> do
            let editor = B.txt prompt B.<+>
                    withAutocomplete (error "no popup needs no chat state") completion (B.txt "draft")
                pane = B.hLimit 22 (B.fill ' ') B.<+> B.vBorder B.<+>
                    (B.padTop B.Max card B.<=> editor)
                picture = B.renderWidget Nothing [pane] display
                rows = [TL.toStrict $ mconcat [textSpanText op | op@TextSpan{} <- toList row]
                       | row <- toList $ displayOpsForPic picture display]
            filter (T.isInfixOf "…") rows @?= []
            assertBool "metadata and preview survive the final picture" $
                all (\line -> any (T.isInfixOf line) rows) [metadata, preview]
    , testCase "ellipsis fits CJK terminal columns" $ do
        ellipsize 5 "审批回复" @?= "审批…"
        ellipsize 4 "审批" @?= "审批"
    ]
    where
        root = PI (Id "root")
        running = record 240000 $
            "{\"active\":{\"state\":\"running\",\"started_at\":60000,\"activity\":\"Bash: make\"}," <>
            "\"queued\":null,\"steered\":0,\"last\":null,\"ttl_ms\":90000,\"sent_at\":240000}"
        record :: Int -> BL.ByteString -> BL.ByteString
        record at snap =
            "{\"thread_id\":\"root\",\"channel_id\":\"channel\",\"bot_id\":\"bot\"," <>
            "\"bot_name\":\"codex\",\"snapshot\":" <> snap <> ",\"updated_at\":" <> A.encode at <> "}"

decode :: A.FromJSON a => BL.ByteString -> IO a
decode = either fail pure . A.eitherDecode
