module Matterhorn.Draw.Topics
  ( drawThreadBrowser
  , drawTopicsSidebar
  )
where

import           Prelude ()
import           Matterhorn.Prelude

import           Brick
import           Brick.Widgets.Border
import           Brick.Widgets.Center ( hCenter )
import           Brick.Widgets.List ( listAttr, listSelectedAttr, listSelectedFocusedAttr )
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Graphics.Vty as Vty

import           Network.Mattermost.Types ( TeamId, idString )

import           Matterhorn.Draw.Util ( fitText, mkChannelName )
import           Matterhorn.Themes
import           Matterhorn.ThreadStatus ( relativeActivity, threadIsRunning )
import           Matterhorn.Topics
import           Matterhorn.Types


drawTopicsSidebar :: ChatState -> TeamId -> Widget Name
drawTopicsSidebar st tId = vBox $
    drawEntry AllThreads unreadAll "Threads" Nothing :
    clickable ThreadBrowserSidebarHeading (hBorderWithLabel $ txt heading) :
    [ drawEntry (Topic $ summaryName summary) (summaryUnread summary > 0)
        ("📁 " <> summaryName summary) (Just $ summaryCount summary)
    | summary <- summaries
    ]
    where
        team = st^.csTeam(tId)
        selection = browserSelection <$> team^.tsTopicBrowser
        collapsed = team^.tsTopicsCollapsed
        heading = if collapsed then "主题 ▸" else "主题 ▾"
        dat = st^.csTopicData
        summaries = maybe [] (visibleTopics collapsed selection) dat
        unreadAll = fromMaybe False $ do
            d <- dat
            return $ any (\row -> rowUnread row && rowId row `S.member` followedThreads tId d) $
                     topicThreads d
        drawEntry entry unread label count =
            clickable (ThreadBrowserSidebarEntry entry) $
            (if selection == Just entry then visible . withDefAttr currentChannelNameAttr else id) $
            (if unread then bold else id) $
            padRight Max (fitText label) <+> maybe emptyWidget (txt . ("  " <>) . number) count

drawThreadBrowser :: ChatState -> TeamId -> TopicBrowser -> Widget Name
drawThreadBrowser st tId browser =
    header <=> hBorder <=> picker <=> contents
    where
        dat = st^.csTopicData
        rows = maybe [] (browserRows tId browser) dat
        filters = maybe [] (browserFilters browser) dat
        selected = rowId <$> selectedThread browser rows
        focused = st^.csTeam(tId).tsMessageInterfaceFocus == FocusCurrentChannel
        heading = case browserSelection browser of
            AllThreads -> "← Threads"
            Topic name -> "← 📁 " <> name <> " " <> number (maybe 0 snd $ listToMaybe filters)

        header = withDefAttr channelHeaderAttr $
            padRight Max (clickable ThreadBrowserBack $ fitText heading) <+>
            case filterChoice of
                Nothing -> emptyWidget
                Just choice -> clickable ThreadBrowserFilter $ Widget Fixed Fixed $ do
                    width <- (^.availWidthL) <$> getContext
                    render $ hLimit (width `div` 2) $ padLeft (Pad 1) $ fitText (filterLabel choice <> " ▾")
        filterChoice = find ((== browserSubtopic browser) . fst) filters <|> listToMaybe filters
        filterLabel (sub, count) = fromMaybe "全部" sub <> " (" <> number count <> ")"

        picker = case browserPicker browser of
            Just filterIndex | not (null filters) ->
                padLeft Max $ hLimit 42 $ border $
                    vLimit (min 8 $ length filters) $
                    withDefAttr listAttr $ viewport (ThreadBrowserFilterList tId) Vertical $
                    vBox $ zipWith (drawFilter filterIndex) [0..] filters
            _ -> emptyWidget
        drawFilter current index choice =
            clickable (ThreadBrowserFilterItem index) $
            (if index == current then withDefAttr listSelectedFocusedAttr else id) $
            padRight Max $ fitText $ filterLabel choice

        contents
            | not (null rows) = withDefAttr listAttr $
                viewport (ThreadBrowserList tId) Vertical $ vBox $
                zipWith renderRow [0 :: Int ..] rows
            | st^.csTopicsLoading = notice "正在加载…"
            | isNothing dat = notice "无法加载 Threads"
            | Topic _ <- browserSelection browser
            , Just _ <- dat >>= topicRequestError = notice "无法加载主题"
            | otherwise = notice "暂无话题"
        notice label = hCenter (fitText label) <=> fill ' '
        -- Every other thread gets a light background (zebra stripes)
        -- so neighbouring threads stay apart without separator lines.
        renderRow index row
            | Just (rowId row) == selected = visible $ withDefAttr selectionAttr $ drawRow st row
            | odd index = withDefAttr threadStripeAttr $ drawRow st row
            | otherwise = drawRow st row
        selectionAttr = if focused then listSelectedFocusedAttr else listSelectedAttr

drawRow :: ChatState -> ThreadRow -> Widget Name
drawRow st row =
    clickable (ThreadBrowserRow $ rowId row) $ vBox
        [ titleLine
        , dim $ padRight Max $ fitText $ if T.null (rowPreview row) then " " else rowPreview row
        , padRight Max $ fitText $ T.intercalate " · " $ filter (not . T.null) [replies, activity]
        -- Breathing room under each thread, inside its stripe.
        , padRight Max $ txt " "
        ]
    where
        now = st^.csBridgeNow
        author = fromMaybe "" $ rowAuthor row >>= (\uId -> displayNameForUserId uId st)
        channel = case st^?csChannel(rowChannel row).ccInfo of
            Just info -> mkChannelName st info
            Nothing | not (T.null $ rowChannelLabel row) -> rowChannelLabel row
                    | otherwise -> idString $ rowChannel row
        activity = relativeActivity (st^.timeZone) now (rowActivity row)
        replies = number (rowReplies row) <> " 条回复" <> runningGlyph
        -- "📌 title  by author @channel": the title gives way (…) so the
        -- author and channel always stay visible.
        byline = T.concat [ "  by " <> author | not (T.null author) ] <> "  @" <> T.dropWhile (`elem` ("~@" :: String)) channel
        flags = (if rowUnread row then " ●" else "") <> (if rowRelated row then " 关联" else "")
        titleLine = Widget Greedy Fixed $ do
            width <- (^.availWidthL) <$> getContext
            let reserved = textWidth byline + textWidth flags
            render $ hBox
                [ bold $ hLimit (max 8 (width - reserved)) $ fitText $ "📌 " <> rowTitle row
                , padRight Max $ dim $ fitText byline
                , if T.null flags then emptyWidget else fitText flags
                ]
        runningGlyph = if threadIsRunning now (rowId row) (st^.csBridgeStatuses) then " ⚙" else ""

dim :: Widget Name -> Widget Name
dim = modifyDefAttr (`Vty.withStyle` Vty.dim)

bold :: Widget Name -> Widget Name
bold = modifyDefAttr (`Vty.withStyle` Vty.bold)

number :: Int -> Text
number = T.pack . show
