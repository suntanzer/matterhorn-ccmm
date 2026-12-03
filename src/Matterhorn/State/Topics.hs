module Matterhorn.State.Topics
  ( refreshTopics
  , showTopics
  , showThreadBrowser
  , backFromThreadBrowser
  , toggleTopics
  , moveSidebarSelection
  , moveThreadBrowserSelection
  , toggleSubtopicPicker
  , chooseSubtopic
  , activateThreadBrowserSelection
  , openBrowserThread
  )
where

import           Prelude ()
import           Matterhorn.Prelude

import           Brick ( lookupViewport, makeVisible, setTop, viewportScroll, vpTop, vScrollToBeginning )
import           Control.Exception ( SomeException, try )
import qualified Data.HashMap.Strict as HM
import           Data.List ( elemIndex )
import qualified Data.Set as S
import qualified Data.Text as T
import           Lens.Micro.Platform ( (.=), (%=) )

import qualified Network.Mattermost.Endpoints as MM
import           Network.Mattermost.Exceptions ( MattermostError )
import           Network.Mattermost.Types ( TeamId, PostId, UserParam(UserMe), channelTeamId )

import           Matterhorn.State.Async
import           Matterhorn.State.Channels
import           Matterhorn.State.Common ( invalidateChannelRenderingCache )
import           Matterhorn.State.Teams ( setTeam )
import           Matterhorn.State.ThreadWindow
import           Matterhorn.ThreadStatus ( currentMillis )
import           Matterhorn.ThreadTitle ( threadTitle )
import           Matterhorn.Topics
import           Matterhorn.Types
import qualified Matterhorn.Zipper as Z


refreshTopics :: Bool -> MH ()
refreshTopics force = do
    busy <- use csTopicsLoading
    lastFetch <- use csTopicsFetchedAt
    now <- liftIO currentMillis
    when (not busy && (force || maybe True (\at -> now - at >= 60000) lastFetch)) $ do
        csTopicsLoading .= True
        teams <- HM.keys <$> use csTeams
        session <- getSession
        doAsyncWith Normal $ do
            result <- try $ loadTopicData teams (fst . threadTitle) session
            received <- currentMillis
            return $ Just $ Work "refreshTopics" $ do
                csTopicsLoading .= False
                csTopicsFetchedAt .= Just received
                case result of
                    Left (err :: SomeException) ->
                        mhLog LogGeneral $ "Could not load threads: " <> T.pack (show err)
                    Right dat -> do
                        csTopicData .= Just dat
                        collapsed <- use (csResources.crConfiguration.configCollapsedThreadsL)
                        when collapsed $ withCurrentTeam $ \tId -> do
                            current <- use (csCurrentChannelId tId)
                            forM_ current invalidateChannelRenderingCache
                        scheduleUserFetches $ map UserFetchById $ S.toList $ S.fromList $
                            mapMaybeAuthor $ HM.elems $ topicThreads dat
  where
    mapMaybeAuthor = catMaybes . map rowAuthor

showTopics :: TeamId -> MH ()
showTopics tId = do
    csTeam(tId).tsTopicsCollapsed .= False
    showThreadBrowser tId AllThreads
    refreshTopics True

showThreadBrowser :: TeamId -> TopicSelection -> MH ()
showThreadBrowser tId selection = do
    detail <- use (csTeam(tId).tsThreadBrowserReturn)
    case detail of
        Just bookmark@(ThreadBrowserReturn _ previous _) | browserSelection previous == selection ->
            restoreThreadBrowser tId bookmark
        _ -> do
            old <- use (csTeam(tId).tsTopicBrowser)
            when ((browserSelection <$> old) /= Just selection) $ do
                closeThreadWindow tId
                csTeam(tId).tsTopicBrowser .= Just (TopicBrowser selection Nothing Nothing Nothing Nothing)
                mh $ vScrollToBeginning $ viewportScroll (ThreadBrowserList tId)
            csTeam(tId).tsMessageInterfaceFocus .= FocusCurrentChannel
            mh $ makeVisible $ ThreadBrowserSidebarEntry selection
            refreshTopics False

backFromThreadBrowser :: TeamId -> MH ()
backFromThreadBrowser tId = do
    detail <- use (csTeam(tId).tsThreadBrowserReturn)
    case detail of
        Just bookmark -> restoreThreadBrowser tId bookmark
        Nothing -> do
            browser <- use (csTeam(tId).tsTopicBrowser)
            case browser of
                Just b | isJust (browserPicker b) ->
                    modifyBrowser tId $ \v -> v { browserPicker = Nothing }
                Just b | Topic _ <- browserSelection b -> showThreadBrowser tId AllThreads
                Just _ -> leaveThreadBrowser tId
                Nothing -> return ()

restoreThreadBrowser :: TeamId -> ThreadBrowserReturn -> MH ()
restoreThreadBrowser tId (ThreadBrowserReturn origin browser top) = do
    teams <- use csTeams
    let returnTeam = if HM.member origin teams then origin else tId
    closeThreadWindow tId
    when (returnTeam /= tId) $ do
        csTeam(tId).tsTopicBrowser .= Nothing
        closeThreadWindow returnTeam
        setTeam returnTeam
    csTeam(returnTeam).tsTopicBrowser .= Just browser
    mh $ setTop (viewportScroll $ ThreadBrowserList returnTeam) top
    mh $ makeVisible $ ThreadBrowserSidebarEntry $ browserSelection browser

leaveThreadBrowser :: TeamId -> MH ()
leaveThreadBrowser tId = do
    csTeam(tId).tsTopicBrowser .= Nothing
    closeThreadWindow tId

toggleTopics :: TeamId -> MH ()
toggleTopics tId = do
    csTeam(tId).tsTopicsCollapsed %= not
    refreshTopics False

-- Traverse the Threads entry, visible topics and channel zipper as one
-- circular list, without putting synthetic channel IDs in the zipper.
moveSidebarSelection :: TeamId -> Int -> MH ()
moveSidebarSelection tId step = do
    dat <- use csTopicData
    collapsed <- use (csTeam(tId).tsTopicsCollapsed)
    selection <- fmap browserSelection <$> use (csTeam(tId).tsTopicBrowser)
    channels <- use (csTeam(tId).tsFocus)
    let topicsInSidebar = AllThreads :
            maybe [] (map (Topic . summaryName) . visibleTopics collapsed selection) dat
        entries = map Left topicsInSidebar <>
            map (Right . channelListEntryChannelId) (toList channels)
        focused = (Left <$> selection) <|> (Right . channelListEntryChannelId <$> Z.focus channels)
        index = fromMaybe 0 (focused >>= (`elemIndex` entries))
    case drop ((index + step) `mod` length entries) entries of
        Left topic : _ -> showThreadBrowser tId topic
        Right cId : _ -> do
            when (isJust selection) $ leaveThreadBrowser tId
            resetReturnChannel tId
            setFocus tId cId
        [] -> return ()

moveThreadBrowserSelection :: TeamId -> Int -> MH ()
moveThreadBrowserSelection tId delta = withBrowserData tId $ \browser dat ->
    case browserPicker browser of
        Just index ->
            let upper = length (browserFilters browser dat) - 1
                next = max 0 $ min upper (index + delta)
            in do
                modifyBrowser tId $ \b -> b { browserPicker = Just next }
                mh $ makeVisible $ ThreadBrowserFilterItem next
        Nothing -> do
            let rows = browserRows tId browser dat
                ids = map rowId rows
                current = selectedThread browser rows >>= ((`elemIndex` ids) . rowId)
                next = max 0 $ min (length ids - 1) (fromMaybe 0 current + delta)
                nextId = listToMaybe $ drop next ids
            modifyBrowser tId $ \b -> b { browserCursor = nextId
                                        , browserOpening = Nothing }
            forM_ nextId $ mh . makeVisible . ThreadBrowserRow

toggleSubtopicPicker :: TeamId -> MH ()
toggleSubtopicPicker tId = withBrowserData tId $ \browser dat ->
    unless (null $ browserFilters browser dat) $ do
        csTeam(tId).tsMessageInterfaceFocus .= FocusCurrentChannel
        let picker = case browserPicker browser of
                Just _ -> Nothing
                Nothing -> Just $ fromMaybe 0 $
                    elemIndex (browserSubtopic browser) (map fst $ browserFilters browser dat)
        modifyBrowser tId $ \b -> b { browserPicker = picker }
        forM_ picker $ mh . makeVisible . ThreadBrowserFilterItem

chooseSubtopic :: TeamId -> Int -> MH ()
chooseSubtopic tId index = withBrowserData tId $ \browser dat -> do
    forM_ (listToMaybe $ drop index $ browserFilters browser dat) $ \(sub, _) -> do
        modifyBrowser tId $ \b -> b { browserSubtopic = sub, browserPicker = Nothing
                                    , browserCursor = Nothing, browserOpening = Nothing }
        mh $ vScrollToBeginning $ viewportScroll (ThreadBrowserList tId)

activateThreadBrowserSelection :: TeamId -> MH ()
activateThreadBrowserSelection tId = withBrowserData tId $ \browser dat ->
    case browserPicker browser of
        Just index -> chooseSubtopic tId index
        Nothing -> forM_ (selectedThread browser $ browserRows tId browser dat) $
            openBrowserThread tId . rowId

openBrowserThread :: TeamId -> PostId -> MH ()
openBrowserThread origin pId = withBrowserData origin $ \browser dat -> do
    let found = find ((== pId) . rowId) $ browserRows origin browser dat
    forM_ found $ \row -> do
        let cId = rowChannel row
        modifyBrowser origin $ \b -> b { browserCursor = Just pId, browserOpening = Just pId }
        loaded <- preuse (csChannel(cId).ccInfo)
        case loaded of
            Just info -> open cId (info^.cdTeamId)
            Nothing -> do
                session <- getSession
                doAsyncWith Preempt $ do
                    result <- try $ do
                        chan <- MM.mmGetChannel cId session
                        membership <- try $ MM.mmGetChannelMember cId UserMe session
                        return (chan, either (\(_ :: MattermostError) -> Nothing) Just membership)
                    return $ Just $ Work "openBrowserThread" $ do
                        allowed <- stillOpening origin
                        when allowed $ case result of
                            Left (err :: SomeException) -> do
                                modifyBrowser origin $ \b -> b { browserOpening = Nothing }
                                mhError $ GenericError $ "Could not open thread: " <> T.pack (show err)
                            Right (chan, member) -> do
                                forM_ member $ refreshChannel SidebarUpdateImmediate chan
                                open cId (channelTeamId chan)
    where
        stillOpening :: TeamId -> MH Bool
        stillOpening tId = do
            currentTeam <- use csCurrentTeamId
            if currentTeam /= Just tId then return False else do
                browser <- use (csTeam(tId).tsTopicBrowser)
                return $ (browser >>= browserOpening) == Just pId
        open cId channelTeam = do
            ts <- use csTeams
            let tId = fromMaybe origin channelTeam
            if HM.member tId ts
                then do
                    saved <- use (csTeam(origin).tsTopicBrowser)
                    forM_ saved $ \source -> do
                        viewport <- mh $ lookupViewport $ ThreadBrowserList origin
                        let top = maybe 0 (^.vpTop) viewport
                            previous = source { browserOpening = Nothing }
                        when (tId /= origin) $ do
                            csTeam(origin).tsTopicBrowser .= Just previous
                            setTeam tId
                        detail <- use (csTeam(tId).tsThreadBrowserReturn)
                        when (isJust detail) $ closeThreadWindow tId
                        known <- preuse (csChannel(cId))
                        forM_ known $ const $ setFocus tId cId
                        csTeam(tId).tsTopicBrowser .= Just source
                        openThreadWindowWhen tId cId pId (stillOpening tId) $ \opened -> do
                            modifyBrowser tId $ \b -> b { browserOpening = Nothing }
                            when opened $ do
                                returnTop <- if tId == origin
                                    then maybe top (^.vpTop) <$> mh (lookupViewport $ ThreadBrowserList origin)
                                    else return top
                                csTeam(tId).tsThreadBrowserReturn .= Just (ThreadBrowserReturn origin previous returnTop)
                        mh $ makeVisible $ ThreadBrowserSidebarEntry $ browserSelection source
                else do
                    modifyBrowser origin $ \b -> b { browserOpening = Nothing }
                    mhError $ GenericError "This thread belongs to a team you have not joined."

withBrowserData :: TeamId -> (TopicBrowser -> TopicData -> MH ()) -> MH ()
withBrowserData tId act = do
    browser <- use (csTeam(tId).tsTopicBrowser)
    dat <- use csTopicData
    forM_ ((,) <$> browser <*> dat) (uncurry act)

modifyBrowser :: TeamId -> (TopicBrowser -> TopicBrowser) -> MH ()
modifyBrowser tId f = csTeam(tId).tsTopicBrowser %= fmap f
