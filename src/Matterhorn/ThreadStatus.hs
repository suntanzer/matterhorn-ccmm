module Matterhorn.ThreadStatus
  ( BridgeStatuses
  , StatusUpdate(..)
  , StatusResponse(..)
  , threadStatusEvent
  , currentMillis
  , updateBridgeStatus
  , threadIsRunning
  , describeThreadStatus
  , relativeActivity
  )
where

import           Prelude ()
import           Matterhorn.Prelude

import           Data.Aeson ( FromJSON(..), withObject, (.:), (.:?), (.!=) )
import           Data.List ( sortOn )
import qualified Data.Map.Strict as M
import           Data.Ord ( Down(..) )
import qualified Data.Text as T
import           Data.Time.Clock.POSIX ( getPOSIXTime )
import           Data.Time.Format ( defaultTimeLocale, formatTime )
import           Data.Time.LocalTime.TimeZone.Series ( utcToLocalTime' )

import           Network.Mattermost.Types ( ChannelId, PostId, UserId, timeFromServer, withServerTime )


data Active = Active Text Integer Text Integer
data Queued = Queued Int Int Text
data LastResult = LastResult Text Integer

data Snapshot = Snapshot
    { active :: Maybe Active
    , queued :: Maybe Queued
    , steered :: Int
    , lastResult :: Maybe LastResult
    , ttl :: Integer
    }

data StatusUpdate = StatusUpdate
    { statusThread :: PostId
    , statusChannel :: ChannelId
    , statusBot :: UserId
    , statusBotName :: Text
    , snapshot :: Snapshot
    , updatedAt :: Integer
    }

data StatusResponse = StatusResponse [StatusUpdate] Integer

instance FromJSON Active where
    parseJSON = withObject "active bridge request" $ \o ->
        Active <$> o .: "state" <*> (o .:? "started_at" .!= 0)
              <*> (o .:? "activity" .!= "") <*> (o .:? "waiting_since" .!= 0)

instance FromJSON Queued where
    parseJSON = withObject "queued bridge requests" $ \o ->
        Queued <$> o .: "count" <*> o .: "position" <*> o .: "reason"

instance FromJSON LastResult where
    parseJSON = withObject "bridge result" $ \o ->
        LastResult <$> o .: "state" <*> o .: "at"

instance FromJSON Snapshot where
    parseJSON = withObject "bridge snapshot" $ \o ->
        Snapshot <$> o .:? "active" <*> o .:? "queued" <*> (o .:? "steered" .!= 0)
                 <*> o .:? "last" <*> (o .:? "ttl_ms" .!= 90000)

instance FromJSON StatusUpdate where
    parseJSON = withObject "stored bridge status" $ \o ->
        StatusUpdate <$> o .: "thread_id" <*> o .: "channel_id" <*> o .: "bot_id"
                     <*> o .: "bot_name" <*> o .: "snapshot" <*> o .: "updated_at"

instance FromJSON StatusResponse where
    parseJSON = withObject "bridge status response" $ \o ->
        StatusResponse <$> o .: "statuses" <*> o .: "server_time"

data TimedStatus = TimedStatus
    { entry :: StatusUpdate
    , clockOffset :: Integer
    , steerNoticeAt :: Maybe Integer
    }

type BridgeStatuses = M.Map PostId (M.Map UserId TimedStatus)

threadStatusEvent :: Text
threadStatusEvent = "custom_com.custom.thread-topic_thread_status"

currentMillis :: IO Integer
currentMillis = floor . (* 1000) <$> getPOSIXTime

-- | Use the server's time on GET so opening an old thread does not renew its
-- snapshot. For a WebSocket push, the plugin's update time is the send time.
updateBridgeStatus :: Integer -> Integer -> StatusUpdate -> BridgeStatuses -> BridgeStatuses
updateBridgeStatus now serverNow update =
    M.alter (Just . M.alter replace (statusBot update) . maybe M.empty id) (statusThread update)
    where
        replace previous
            | Just prev <- previous, updatedAt (entry prev) >= updatedAt update = previous
            | otherwise = Just $ TimedStatus update (now - serverNow) notice
            where
                oldCount = maybe 0 (steered . snapshot . entry) previous
                notice
                    | steered (snapshot update) > oldCount = Just $ min now (updatedAt update + now - serverNow)
                    | otherwise = steerNoticeAt =<< previous

isLive :: Integer -> TimedStatus -> Bool
isLive now status =
    let update = entry status
        snap = snapshot update
        lifetime = if ttl snap > 0 then ttl snap else 90000
    in now - (updatedAt update + clockOffset status) <= lifetime

threadIsRunning :: Integer -> PostId -> BridgeStatuses -> Bool
threadIsRunning now pId = any running . M.findWithDefault M.empty pId
    where
        running status = case active (snapshot (entry status)) of
            Just (Active "running" _ _ _) -> isLive now status
            _ -> False

describeThreadStatus :: TimeZoneSeries -> Integer -> PostId -> BridgeStatuses -> Text
describeThreadStatus tz now pId statuses =
    case waiting of
        name : _ -> oneLine $ "❓ " <> name <> " 等你回答"
        [] -> case concatMap liveItems byBot of
            [] -> maybe "" describeLast $ listToMaybe $ sortOn (Down . snd) results
            items -> let rotation = fromInteger ((now `div` 5000) `mod` toInteger (length items))
                     in maybe "" oneLine $ listToMaybe $ drop rotation items
    where
        byBot = sortOn (Down . updatedAt . entry) $ M.elems $ M.findWithDefault M.empty pId statuses
        waiting = [ statusBotName (entry status)
                  | status <- byBot
                  , Just (Active state _ _ _) <- [active (snapshot (entry status))]
                  , "waiting" `T.isPrefixOf` state
                  ]
        liveItems status
            | not (isLive now status) = []
            | otherwise = running <> queue
            where
                update = entry status
                snap = snapshot update
                running = case active snap of
                    Just (Active "running" started activity _) ->
                        let elapsed = now - ((if started > 0 then started else updatedAt update) + clockOffset status)
                        in ("⚙ 运行中 · " <> duration elapsed <>
                            (if T.null activity then "" else " · " <> activity)) :
                           [ "↪ 已收到你的补充（" <> number (steered snap) <> " 条）"
                           | steered snap > 0
                           , Just at <- [steerNoticeAt status]
                           , now - at <= 30000
                           ]
                    _ -> []
                queue = case queued snap of
                    Just (Queued count position reason) | count > 0 ->
                        [if reason == "same_thread"
                         then "⏳ 另有 " <> number count <> " 条待处理"
                         else "⏳ 排队中 · 第 " <> number position <> " 位"]
                    _ -> []
        results = [ (state, at + clockOffset status)
                  | status <- byBot
                  , Just (LastResult state at) <- [lastResult (snapshot (entry status))]
                  , state `elem` ["failed", "cancelled", "completed"]
                  , now - (at + clockOffset status) <= 600000
                  ]
        describeLast (state, at) =
            let label = case state of
                    "failed" -> "⚠ 失败"
                    "cancelled" -> "⏹ 已取消"
                    _ -> "✓ 已回复"
            in label <> " · " <> relativeActivity tz now at
        duration elapsed
            | elapsed < 60000 = "不到 1 分钟"
            | otherwise = number (elapsed `div` 60000) <> " 分钟"
        oneLine = limit . T.unwords . T.words
        limit value
            | T.length value > 100 = T.take 99 value <> "…"
            | otherwise = value

relativeActivity :: TimeZoneSeries -> Integer -> Integer -> Text
relativeActivity tz now at
    | elapsed < 60000 = "刚刚"
    | elapsed < 3600000 = number (elapsed `div` 60000) <> " 分钟前"
    | elapsed < 86400000 = number (elapsed `div` 3600000) <> " 小时前"
    | otherwise = T.pack $ formatTime defaultTimeLocale "%-m月%-d日" localTime
    where
        elapsed = now - at
        localTime = utcToLocalTime' tz $ withServerTime $ timeFromServer at

number :: Show a => a -> Text
number = T.pack . show
