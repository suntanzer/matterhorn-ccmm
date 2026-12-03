{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE RankNTypes #-}
module Matterhorn.Events.Main
  ( onEventMain
  , mainKeyHandlers
  , mainKeybindings
  , threadBrowserKeyHandlers
  )
where

import           Prelude ()
import           Matterhorn.Prelude

import           Brick.Main ( viewportScroll, vScrollBy )
import           Brick.Keybindings
import qualified Graphics.Vty as Vty

import           Network.Mattermost.Types ( TeamId )

import           Matterhorn.HelpTopics
import           Matterhorn.Events.MessageInterface
import           Matterhorn.Events.ThreadWindow
import           Matterhorn.State.ChannelSelect
import           Matterhorn.State.Channels
import           Matterhorn.State.ChannelList ( updateSidebar )
import           Matterhorn.State.Help
import           Matterhorn.State.Messages ( toggleCollapsedThreads )
import           Matterhorn.State.Teams
import           Matterhorn.State.PostListWindow ( enterFlaggedPostListMode )
import           Matterhorn.State.Topics
import           Matterhorn.Types

onEventMain :: TeamId -> Vty.Event -> MH ()
onEventMain tId =
    void .
    handleEventWith [ mhHandleKeyboardEvent (mainKeybindings tId)
                    , \e -> do
                        detail <- use (csTeam(tId).tsThreadBrowserReturn)
                        if isJust detail
                            then mhHandleKeyboardEvent (browserThreadKeybindings tId) e
                            else return False
                    , \e -> do
                        st <- use id
                        case st^.csTeam(tId).tsMessageInterfaceFocus of
                            FocusThread -> onEventThreadWindow tId e
                            FocusCurrentChannel
                                | isJust (st^.csTeam(tId).tsTopicBrowser) ->
                                    mhHandleKeyboardEvent
                                        (\kc -> unsafeKeyDispatcher kc $ threadBrowserKeyHandlers tId) e
                            FocusCurrentChannel -> do
                                mCid <- use (csCurrentChannelId(tId))
                                case mCid of
                                    Nothing -> return False
                                    Just cId -> handleMessageInterfaceEvent tId (csChannelMessageInterface(cId)) e
                    ]

mainKeybindings :: TeamId -> KeyConfig KeyEvent -> KeyDispatcher KeyEvent MH
mainKeybindings tId kc = unsafeKeyDispatcher kc (mainKeyHandlers tId)

browserThreadKeybindings :: TeamId -> KeyConfig KeyEvent -> KeyDispatcher KeyEvent MH
browserThreadKeybindings tId kc = unsafeKeyDispatcher kc
    [ onEvent CancelEvent "Return to the Threads list" $ backFromThreadBrowser tId ]

mainKeyHandlers :: TeamId -> [MHKeyEventHandler]
mainKeyHandlers tId =
    [ onEvent ShowHelpEvent
        "Show this help screen" $ do
        showHelpScreen tId mainHelpTopic

    , onEvent
        EnterFastSelectModeEvent
        "Enter fast channel selection mode" $
         beginChannelSelect tId

    , onEvent
        ChannelListScrollUpEvent
        "Scroll up in the channel list" $ do
            let vp = viewportScroll $ ChannelListViewport tId
            mh $ vScrollBy vp (-1)

    , onEvent
        ChannelListScrollDownEvent
        "Scroll down in the channel list" $ do
            let vp = viewportScroll $ ChannelListViewport tId
            mh $ vScrollBy vp 1

    , onEvent
        CycleChannelListSorting
        "Cycle through channel list sorting modes" $
        cycleChannelListSortingMode tId

    , onEvent ChangeMessageEditorFocus
        "Cycle between message editors when a thread is open" $
        cycleTeamMessageInterfaceFocus tId

    , onEvent NextChannelEvent "Select the next sidebar entry" $
         moveSidebarSelection tId 1

    , onEvent PrevChannelEvent "Select the previous sidebar entry" $
         moveSidebarSelection tId (-1)

    , onEvent NextUnreadChannelEvent "Change to the next channel with unread messages or return to the channel marked '~'" $
         nextUnreadChannel tId

    , onEvent NextUnreadUserOrChannelEvent
         "Change to the next channel with unread messages preferring direct messages" $
         nextUnreadUserOrChannel tId

    , onEvent LastChannelEvent "Change to the most recently-focused channel" $
         recentChannel tId

    , onEvent ClearUnreadEvent "Clear the current channel's unread / edited indicators" $ do
           withCurrentChannel tId $ \cId _ -> do
               clearChannelUnreadStatus cId
               updateSidebar $ Just tId

    , onEvent EnterFlaggedPostsEvent "View currently flagged posts" $
         enterFlaggedPostListMode tId
    , onEvent EnterTopicsEvent "Open Threads and expand the topics sidebar" $
         showTopics tId
    , onEvent ToggleCollapsedThreadsEvent "Switch between collapsed threads and flat channel messages" $
        toggleCollapsedThreads

    , onEvent ToggleTopicsEvent "Collapse or expand the topics sidebar" $
         toggleTopics tId
    ]

threadBrowserKeyHandlers :: TeamId -> [MHKeyEventHandler]
threadBrowserKeyHandlers tId =
    [ onEvent SelectUpEvent "Select the previous thread or subtopic" $
        moveThreadBrowserSelection tId (-1)
    , onEvent SelectDownEvent "Select the next thread or subtopic" $
        moveThreadBrowserSelection tId 1
    , onEvent ActivateListItemEvent "Open the thread or apply the filter" $
        activateThreadBrowserSelection tId
    , onEvent TopicBrowserFilterEvent "Open the subtopic picker" $
        toggleSubtopicPicker tId
    , onEvent TopicBrowserBackEvent "Return to the previous view" $
        backFromThreadBrowser tId
    , onEvent CancelEvent "Close the picker or return to the previous view" $
        backFromThreadBrowser tId
    ]
