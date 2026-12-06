{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeFamilies #-}
{-|
Module      : Bot.Chat.Driver.QQ
Description : QQ OneBot v11 chat driver
Stability   : experimental
-}

module Bot.Chat.Driver.QQ
  ( QQDriver
  , newQQDriver
  , runQQDriver
  , Config (..)
  , Event (..)
  , ActionResponse (..)
  , incomingMessages
  , eventToIncomingMessage
  , eventToIncomingMessageWith
  , invitationAction
  , forwardedMessagesText
  , readActionResponse
  , getUserAvatar
  , base64FileRef
  , qqResponseSummary
  )
where

import qualified Bot.Chat.Driver.Types as Driver
import qualified Bot.Effect.Chat as Chat
import qualified Bot.Effect.Concurrency as Concurrency
import qualified Bot.Effect.Media as Media
import Bot.Core.Message
import Bot.Prelude
import qualified Control.Concurrent.Chan as Chan
import qualified Data.IORef as IORef
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LazyByteString
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text as Text
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import qualified Network.WebSockets as WS
import qualified Streaming as S
import qualified Streaming.Prelude as S
import qualified Effectful.Concurrent.MVar as MVar
import qualified Effectful.FileSystem as FileSystem
import qualified Effectful.FileSystem.IO.ByteString as FileSystemByteString
import Effectful.Timeout
import Effectful.Process (Process, proc, readCreateProcessWithExitCode)
import qualified System.Exit as Exit

-- ---------------------------------------------------------------------------
-- Config
-- ---------------------------------------------------------------------------

-- | Connection settings for a OneBot v11 websocket endpoint.
data Config = Config
  { host  :: !String
  , port  :: !Int
  , path  :: !String
  , token :: !(Maybe Text)
  , botQQ :: !(Maybe Integer)
  , allowedGroups :: ![Integer]
  , allowedUsers :: ![Integer]
  , allowAllGroups :: !Bool
  , allowAllPrivate :: !Bool
  , blockedGroups :: ![Integer]
  , blockedUsers :: ![Integer]
  , superusers :: ![Integer]
  }
  deriving (Show)

data QQDriver = QQDriver
  { config :: !Config
  , eventChan :: !(Chan.Chan Event)
  , actionChan :: !(Chan.Chan ActionRequest)
  }

newQQDriver :: IOE :> es => Config -> Eff es QQDriver
newQQDriver config = do
  eventChan <- liftIO Chan.newChan
  actionChan <- liftIO Chan.newChan
  pure QQDriver{config, eventChan, actionChan}

instance Driver.ChatDriver QQDriver where
  type ChatDriverEffects QQDriver es = (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, Process :> es, Concurrency.Concurrency :> es, FileSystem.FileSystem :> es, Media.Media :> es)

  driverPlatform _ =
    PlatformQQ

  sendReplyMessage =
    replyToQQ

  sendMergedForward =
    sendMergedForwardQQ

  replyAudio =
    replyAudioQQ

  uploadFile =
    uploadFileQQ

  deleteMessage =
    deleteMessageQQ

  messageOutPolicy _ _ =
    pure (Chat.ChunkedMessage qqStreamingMessageLimit)

  getMessageContent driver message messageId =
    getMessageContentQQ driver message.chatId messageId

  getSenderMemberInfo driver message =
    case (message.kind, message.chatId, message.senderId) of
      (ChatGroup, Just groupId, Just rawUserId)
        | Just userId <- parseIntegerUserId rawUserId ->
        getGroupMemberInfo driver groupId userId
      _ ->
        pure Nothing

  getMemberInfo driver message userId =
    case (message.kind, message.chatId) of
      (ChatGroup, Just groupId)
        | Just numericUserId <- parseIntegerUserId userId ->
          getGroupMemberInfo driver groupId numericUserId
      _ ->
        pure Nothing

  getUserAvatar _ _ userId =
    pure (getUserAvatar <$> parseIntegerUserId userId)

  normalizeMediaRef _ =
    qqPublicImageRef

  listGroupMembers driver message =
    case (message.kind, message.chatId) of
      (ChatGroup, Just groupId) ->
        getGroupMemberList driver groupId
      _ ->
        pure Nothing

  mentionUser =
    mentionUserQQ

  setMemberTitle =
    setGroupMemberTitleQQ

  pokeUser =
    pokeUserQQ

  likeUser =
    likeUserQQ

  setTyping =
    setTypingQQ

setTypingQQ
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> IncomingMessage
  -> Int
  -> Eff es ()
setTypingQQ driver message _timeoutMillis =
  case (message.kind, message.senderId) of
    -- QQ 的「正在输入」只能在私聊里显示：snowluma 的 set_input_status 只认 user_id。
    -- 群里没有对应能力 —— 群里保持安静是有意的（所有者 2026-10-23：怕吵）。
    (ChatPrivate, Just userId)
      | Just numericUserId <- parseIntegerUserId userId -> do
          response <- sendAction driver (Aeson.object
            [ "action" Aeson..= Aeson.String "set_input_status"
            , "params" Aeson..= Aeson.object
                [ "user_id" Aeson..= numericUserId
                , "event_type" Aeson..= (0 :: Int)
                ]
            ])
          when (response.retcode /= Just 0) $ do
            -- quasiquote 里不能写类型注解（#{show (x :: Maybe Integer)} 会炸），
            -- 先算成 Text 再插值 —— 早上在 likeActionResult 那里踩过同一次。
            let rc = maybe "-" (Text.pack . show) (response.retcode :: Maybe Integer)
            -- 提到 info：debug 级别看不到，私聊「正在输入」不亮时无法定位。
            logInfo [i|QQ set_input_status failed: retcode=#{rc}|]
    _ ->
      pure ()


pokeUserQQ
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> IncomingMessage
  -> Text
  -> Eff es (Either Text ())
pokeUserQQ driver message userId =
  case (message.kind, message.chatId) of
    (ChatGroup, Just groupId)
      | Just numericUserId <- parseIntegerUserId userId -> do
          response <- sendAction driver (Aeson.object
            [ "action" Aeson..= Aeson.String "send_poke"
            , "params" Aeson..= Aeson.object
                [ "user_id" Aeson..= numericUserId
                , "group_id" Aeson..= groupId
                ]
            ])
          pokeActionResult "send_poke" response
    (ChatPrivate, _)
      | Just numericUserId <- parseIntegerUserId userId -> do
          response <- sendAction driver (Aeson.object
            [ "action" Aeson..= Aeson.String "send_poke"
            , "params" Aeson..= Aeson.object
                [ "user_id" Aeson..= numericUserId
                ]
            ])
          pokeActionResult "send_poke" response
    _ ->
      pure (Left "只支持在 QQ 群聊或私聊里戳人。")

-- | send_poke 的返回**没有 message_id**（data 是 null），所以不能套
-- responseMessageId 那套 —— 只能看 retcode。0 才算成功；失败时把平台给的
-- message 原样带出去，不要自己编一句「戳失败」（那会掩盖真实原因）。
pokeActionResult :: (KatipE :> es) => Text -> ActionResponse -> Eff es (Either Text ())
pokeActionResult actionName response
  | response.retcode == Just 0 = pure (Right ())
  | otherwise = do
      -- 先算成 Text 再插值：直接在 quasiquote 里 show，结果类型会歧义（GHC-39999）。
      let retcodeText = maybe "-" (Text.pack . show) (response.retcode :: Maybe Integer)
      logWarning [i|QQ #{actionName} failed: retcode=#{retcodeText} data=#{qqResponseSummary response.data_}|]
      pure (Left (fromMaybe "戳一戳失败。" response.message))

likeUserQQ
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> IncomingMessage
  -> Text
  -> Int
  -> Eff es (Either Text ())
likeUserQQ driver _message userId times =
  case parseIntegerUserId userId of
    Just numericUserId -> do
      response <- sendAction driver (Aeson.object
        [ "action" Aeson..= Aeson.String "send_like"
        , "params" Aeson..= Aeson.object
            [ "user_id" Aeson..= numericUserId
            -- 夹到 1..10：QQ 对点赞有单次与每日上限，不能指望调用方自觉。
            , "times" Aeson..= max 1 (min 10 times)
            ]
        ])
      likeActionResult "send_like" response
    Nothing ->
      pure (Left "点赞需要一个数字 QQ 号。")

-- | send_like 和 send_poke 一样：返回里没有 message_id，只看 retcode。
likeActionResult :: (KatipE :> es) => Text -> ActionResponse -> Eff es (Either Text ())
likeActionResult actionName response
  | response.retcode == Just 0 = do
      -- **成功也要留痕**。原来只在失败时写日志，于是「到底调没调、成没成」
      -- 在日志里无从分辨 —— 今天已经三次栽在「静默无痕」上（import json 被 except 吞、
      -- 时长口径算错没人发现、liked 失败不写）。成功那行是唯一能一眼分清的办法。
      logInfo [i|QQ #{actionName} ok: retcode=0|]
      pure (Right ())
  | otherwise = do
      let retcodeText = maybe "-" (Text.pack . show) (response.retcode :: Maybe Integer)
      logWarning [i|QQ #{actionName} failed: retcode=#{retcodeText} data=#{qqResponseSummary response.data_}|]
      pure (Left (fromMaybe "点赞失败。" response.message))

qqStreamingMessageLimit :: Int
qqStreamingMessageLimit = 4000

runQQDriver
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, Concurrency.Concurrency :> es)
  => QQDriver
  -> Eff es a
  -> Eff es a
runQQDriver driver inner = do
  Concurrency.withWorker "qq.connection" (qqConnectionLoop cfg eventChan actionChan) inner
  where
    cfg = driver.config
    eventChan = driver.eventChan
    actionChan = driver.actionChan

receiveEvent :: IOE :> es => QQDriver -> Eff es Event
receiveEvent driver =
  liftIO (Chan.readChan driver.eventChan)

sendAction
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> Aeson.Value
  -> Eff es ActionResponse
sendAction driver value = do
  responseVar <- liftIO newEmptyMVar
  liftIO $ Chan.writeChan driver.actionChan (ActionRequest value responseVar)
  result <- timeout qqActionTimeoutMicroseconds (takeMVar responseVar)
  case result of
    Just response ->
      pure response
    Nothing -> do
      logInfo "QQ action timed out"
      pure failedActionResponse

data ActionRequest = ActionRequest !Aeson.Value !(MVar ActionResponse)

qqConnectionLoop
  :: (IOE :> es, KatipE :> es, Concurrent :> es, Timeout :> es, Concurrency.Concurrency :> es)
  => Config
  -> Chan.Chan Event
  -> Chan.Chan ActionRequest
  -> Eff es ()
qqConnectionLoop cfg eventChan actionChan =
  forever do
    result <- runQQConnectionOnce cfg eventChan actionChan
    case result of
      Right () ->
        logInfo "QQ websocket disconnected; reconnecting"
      Left err ->
        logInfo [i|QQ websocket failed; reconnecting: #{err}|]
    threadDelay qqReconnectDelayMicroseconds

runQQConnectionOnce
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, Concurrency.Concurrency :> es)
  => Config
  -> Chan.Chan Event
  -> Chan.Chan ActionRequest
  -> Eff es (Either String ())
runQQConnectionOnce cfg eventChan actionChan =
  (Right <$> do
    withEffToIO (ConcUnlift Persistent Unlimited) \runInIO ->
      liftIO $ WS.runClient cfg.host cfg.port (websocketPath cfg) \conn ->
        runInIO (runConnection eventChan actionChan conn)
  )
    `catch` \(connectionErr :: WS.ConnectionException) ->
      pure (Left (show connectionErr))
    `catch` \(handshakeErr :: WS.HandshakeException) ->
      pure (Left (show handshakeErr))
    `catch` \(ioErr :: IOException) ->
      pure (Left (show ioErr))
    `catchSync` \err ->
      pure (Left (displayException err))

runConnection
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, Concurrency.Concurrency :> es)
  => Chan.Chan Event
  -> Chan.Chan ActionRequest
  -> WS.Connection
  -> Eff es ()
runConnection eventChan actionChan conn = do
  pendingResponses <- liftIO (newMVar Map.empty)
  actionCounter <- liftIO (newMVar (1 :: Integer))
  done <- liftIO newEmptyMVar
  lastFrameAt <- liftIO (getCurrentTime >>= IORef.newIORef)
  frameReader <- forkConnectionThread "reader" done (readFrames eventChan pendingResponses lastFrameAt conn)
  sender <- forkConnectionThread "sender" done (sendActions actionChan pendingResponses actionCounter conn)
  monitor <- forkConnectionThread "heartbeat-monitor" done (monitorConnectionHeartbeat lastFrameAt)
  reason <- liftIO (takeMVar done)
  logInfo [i|QQ websocket connection ending: #{show reason :: String}|]
  closeWebSocketForReconnect conn
  stopConnectionThread "reader" frameReader
  stopConnectionThread "sender" sender
  stopConnectionThread "heartbeat monitor" monitor
  failPendingResponses pendingResponses
  logInfo "QQ websocket connection ended"

forkConnectionThread
  :: (Concurrency.Concurrency :> es, Concurrent :> es)
  => Text
  -> MVar SomeException
  -> Eff es ()
  -> Eff es Concurrency.Handle
forkConnectionThread label done action = Concurrency.fork [i|qq.websocket.#{label}|] do
  result <- try action
  case result of
    Left err ->
      void (MVar.tryPutMVar done err)
    Right () ->
      void (MVar.tryPutMVar done (toException ThreadKilled))

sendActions
  :: (IOE :> es, KatipE :> es, Concurrent :> es)
  => Chan.Chan ActionRequest
  -> PendingResponses
  -> MVar Integer
  -> WS.Connection
  -> Eff es ()
sendActions actionChan pendingResponses actionCounter conn =
  forever do
    ActionRequest value responseVar <- liftIO (Chan.readChan actionChan)
    echo <- nextActionEcho actionCounter
    let echoedValue = addActionEcho echo value
    MVar.modifyMVar_ pendingResponses \pending ->
      pure (Map.insert echo responseVar pending)
    (liftIO (WS.sendTextData conn (Aeson.encode echoedValue)) `catchSync` \err -> do
      MVar.modifyMVar_ pendingResponses \pending ->
        pure (Map.delete echo pending)
      void $ MVar.tryPutMVar responseVar failedActionResponse
      throwIO err)

failPendingResponses :: (Concurrent :> es) => PendingResponses -> Eff es ()
failPendingResponses pendingResponses = do
  pending <- MVar.modifyMVar pendingResponses \pending ->
    pure (Map.empty, pending)
  traverse_ (flip MVar.tryPutMVar failedActionResponse) pending

closeWebSocketForReconnect :: (IOE :> es, KatipE :> es, Timeout :> es) => WS.Connection -> Eff es ()
closeWebSocketForReconnect conn = do
  result <- timeout qqConnectionCloseTimeoutMicroseconds $
    trySync (liftIO $ WS.sendClose conn ("reconnect" :: Text))
  case result of
    Nothing ->
      logInfo "QQ websocket close timed out during reconnect"
    Just (Left err) ->
      logDebug [i|QQ websocket close during reconnect failed: #{show err :: String}|]
    Just (Right ()) ->
      pure ()

stopConnectionThread :: (Timeout :> es, KatipE :> es, Concurrency.Concurrency :> es) => Text -> Concurrency.Handle -> Eff es ()
stopConnectionThread label resourceHandle = do
  result <- timeout qqConnectionThreadStopTimeoutMicroseconds (Concurrency.cancel resourceHandle.handleId)
  when (isNothing result) $
    logInfo [i|QQ websocket #{label} thread did not stop before reconnect; continuing|]

websocketPath :: Config -> String
websocketPath Config{path, token = Nothing} = path
websocketPath Config{path, token = Just t} =
  path <> separator <> "access_token=" <> Text.unpack t
  where
    separator
      | "?" `isInfixOf` path = "&"
      | otherwise            = "?"

-- ---------------------------------------------------------------------------
-- Streaming
-- ---------------------------------------------------------------------------

-- | Stream OneBot message events as platform-independent messages.
incomingMessages
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, Concurrency.Concurrency :> es, Media.Media :> es)
  => QQDriver
  -> Stream (Of IncomingMessage) (Eff es) ()
incomingMessages driver = do
  event <- S.lift (receiveEvent driver)
  case eventToIncomingMessageWith driver.config event of
    Nothing
      | Just upload <- groupUpload event ->
          S.lift $ Concurrency.fire "qq.group-file-cache" (cacheGroupUpload driver upload)
      | Just action <- invitationAction event ->
          S.lift $ Concurrency.fire "qq.invitation" (acceptInvitation driver action)
      | isHeartbeatEvent event ->
          S.lift $ logDebug "Ignoring QQ heartbeat event"
      | otherwise -> do
          let Event{postType} = event
          S.lift $ logDebug [i|Ignoring QQ event: #{postType}|]
          S.lift $ logInfo [i|Ignoring QQ event: #{postType}|]
    Just parsedMessage -> do
      expanded <- S.lift (expandIncomingForwardedMessage driver parsedMessage)
      message <- S.lift (normalizeQQMessageFiles driver expanded)
      S.lift $ logDebug [i|incoming qq message: #{show message :: String}|]
      S.lift $ logInfo [i|incoming qq message: #{incomingMessageLogLine message}|]
      S.yield message
  incomingMessages driver

-- ---------------------------------------------------------------------------
-- OneBot v11 events
-- ---------------------------------------------------------------------------

readFrames
  :: (IOE :> es, KatipE :> es, Concurrent :> es)
  => Chan.Chan Event
  -> PendingResponses
  -> IORef.IORef UTCTime
  -> WS.Connection
  -> Eff es ()
readFrames eventChan pendingResponses lastFrameAt conn = forever do
  value <- readValue conn
  liftIO (getCurrentTime >>= IORef.writeIORef lastFrameAt)
  case Aeson.fromJSON value of
    Aeson.Success event -> do
      when (isHeartbeatEvent event) do
        logDebug "QQ websocket heartbeat received"
      liftIO $ Chan.writeChan eventChan event
    Aeson.Error _ ->
      case Aeson.fromJSON value of
        Aeson.Success response ->
          dispatchActionResponse pendingResponses response
        Aeson.Error err ->
          logInfo [i|Ignoring malformed QQ frame: #{Text.pack err}|]

-- | Read frames until an action response is found.
readActionResponse :: (IOE :> es, KatipE :> es) => WS.Connection -> Eff es ActionResponse
readActionResponse conn = do
  value <- readValue conn
  case Aeson.fromJSON value of
    Aeson.Success response -> pure response
    Aeson.Error _ ->
      case Aeson.fromJSON value of
        Aeson.Success (_event :: Event) ->
          readActionResponse conn
        Aeson.Error err -> do
          logInfo [i|Ignoring malformed QQ action response: #{Text.pack err}|]
          readActionResponse conn

readValue :: (IOE :> es, KatipE :> es) => WS.Connection -> Eff es Aeson.Value
readValue conn = do
  bytes <- liftIO (WS.receiveData conn :: IO ByteString)
  case Aeson.eitherDecodeStrict bytes of
    Right value -> pure value
    Left err -> do
      logInfo [i|Ignoring malformed QQ frame: #{Text.pack err}|]
      readValue conn

monitorConnectionHeartbeat :: (IOE :> es, KatipE :> es, Concurrent :> es) => IORef.IORef UTCTime -> Eff es ()
monitorConnectionHeartbeat lastFrameAt = forever do
  threadDelay qqHeartbeatCheckMicroseconds
  now <- liftIO getCurrentTime
  lastSeen <- liftIO (IORef.readIORef lastFrameAt)
  let silence = diffUTCTime now lastSeen
  when (silence > qqHeartbeatTimeout) do
    logInfo [i|QQ websocket heartbeat timed out after #{show silence :: String}; reconnecting|]
    throwIO (QQHeartbeatTimeout silence)

failedActionResponse :: ActionResponse
failedActionResponse =
  ActionResponse
    { status = Just "failed"
    , retcode = Nothing
    , data_ = Nothing
    , message = Just "action failed"
    , echo = Nothing
    }

qqActionTimeoutMicroseconds :: Int
qqActionTimeoutMicroseconds =
  40 * 1000000

qqReconnectDelayMicroseconds :: Int
qqReconnectDelayMicroseconds =
  5 * 1000000

qqConnectionCloseTimeoutMicroseconds :: Int
qqConnectionCloseTimeoutMicroseconds =
  2 * 1000000

qqConnectionThreadStopTimeoutMicroseconds :: Int
qqConnectionThreadStopTimeoutMicroseconds =
  2 * 1000000

qqHeartbeatCheckMicroseconds :: Int
qqHeartbeatCheckMicroseconds =
  15 * 1000000

qqHeartbeatTimeout :: NominalDiffTime
qqHeartbeatTimeout =
  90

newtype QQHeartbeatTimeout = QQHeartbeatTimeout NominalDiffTime
  deriving (Show)

instance Exception QQHeartbeatTimeout

-- | Raw OneBot action response.
data ActionResponse = ActionResponse
  { status  :: !(Maybe Text)
  , retcode :: !(Maybe Integer)
  , data_   :: !(Maybe Aeson.Value)
  , message :: !(Maybe Text)
  , echo    :: !(Maybe Text)
  }
  deriving (Show, Generic)

instance Aeson.FromJSON ActionResponse where
  parseJSON = Aeson.withObject "ActionResponse" $ \o -> do
    status <- o Aeson..:? "status"
    retcode <- o Aeson..:? "retcode"
    data_ <- o Aeson..:? "data"
    message <- o Aeson..:? "message"
    echo <- parseEcho o
    pure ActionResponse{..}
    where
      parseEcho o =
        (o Aeson..:? "echo" :: Aeson.Parser (Maybe Text)) >>= \case
          Just value -> pure (Just value)
          Nothing -> do
            raw <- o Aeson..:? "echo"
            pure (TextEncoding.decodeUtf8 . LazyByteString.toStrict . Aeson.encode <$> (raw :: Maybe Aeson.Value))

type PendingResponses = MVar (Map Text (MVar ActionResponse))

nextActionEcho :: Concurrent :> es => MVar Integer -> Eff es Text
nextActionEcho counter =
  MVar.modifyMVar counter \value ->
    pure (value + 1, [i|cosmobot-#{value}|])

addActionEcho :: Text -> Aeson.Value -> Aeson.Value
addActionEcho echo value =
  case value of
    Aeson.Object obj ->
      Aeson.Object (KeyMap.insert "echo" (Aeson.String echo) obj)
    _ ->
      value

dispatchActionResponse
  :: (IOE :> es, KatipE :> es, Concurrent :> es)
  => PendingResponses
  -> ActionResponse
  -> Eff es ()
dispatchActionResponse pendingResponses response =
  case response.echo of
    Nothing ->
      logInfo "Ignoring QQ action response without echo"
    Just echo -> do
      waiter <- MVar.withMVar pendingResponses \pending ->
        pure (Map.lookup echo pending)
      case waiter of
        Nothing ->
          logInfo [i|Ignoring QQ action response with unknown echo: #{echo}|]
        Just responseVar ->
          void $ MVar.tryPutMVar responseVar response

-- | Reply to a QQ private or group message.
replyToQQ
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, FileSystem.FileSystem :> es, Media.Media :> es)
  => QQDriver
  -> IncomingMessage
  -> Text
  -> Eff es (Either Text MessageId)
replyToQQ driver message body =
  case (message.kind, message.chatId, message.senderId) of
    (ChatGroup, Just groupId, _) -> do
      if length (Chat.replyImageUrls body) >= 2
        then sendMergedForwardQQ driver message [automaticImageForwardNode driver body]
        else do
          qqMessage <- replyMessage message body
          response <- sendAction driver (Aeson.object
            [ "action" Aeson..= Aeson.String "send_group_msg"
            , "params" Aeson..= Aeson.object
                [ "group_id" Aeson..= groupId
                , "message" Aeson..= qqMessage
                ]
            ])
          qqMessageIdResult "send_group_msg" response
    (ChatPrivate, _, Just rawUserId)
      | Just userId <- parseIntegerUserId rawUserId -> do
      qqMessage <- replyMessage message body
      response <- sendAction driver (Aeson.object
        [ "action" Aeson..= Aeson.String "send_private_msg"
        , "params" Aeson..= Aeson.object
            [ "user_id" Aeson..= userId
            , "message" Aeson..= qqMessage
            ]
        ])
      qqMessageIdResult "send_private_msg" response
    _ -> pure (Left "QQ reply requires a QQ group id or private sender id.")

-- Keep multi-image replies inside one QQ merged-forward message.  A single
-- node preserves the original text and all images without creating a burst
-- of ordinary group messages.
automaticImageForwardNode
  :: QQDriver
  -> Text
  -> Aeson.Value
automaticImageForwardNode driver body =
  Aeson.object
    [ "type" Aeson..= Aeson.String "node"
    , "data" Aeson..= Aeson.object
        [ "name" Aeson..= Aeson.String "FM"
        , "uin" Aeson..= Text.pack (show (fromMaybe 0 driver.config.botQQ :: Integer))
        , "content" Aeson..= content
        ]
    ]
  where
    textContent =
      [ Aeson.object
          [ "type" Aeson..= Aeson.String "text"
          , "data" Aeson..= Aeson.object ["text" Aeson..= Chat.renderReplyBody body]
          ]
      | not (Text.null (Text.strip (Chat.renderReplyBody body)))
      ]
    imageContent =
      [ Aeson.object
          [ "type" Aeson..= Aeson.String "image"
          , "data" Aeson..= Aeson.object ["file" Aeson..= imageUrl]
          ]
      | imageUrl <- Chat.replyImageUrls body
      ]
    content = textContent <> imageContent

sendMergedForwardQQ
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, FileSystem.FileSystem :> es, Media.Media :> es)
  => QQDriver
  -> IncomingMessage
  -> [Aeson.Value]
  -> Eff es (Either Text MessageId)
sendMergedForwardQQ driver message nodes =
  case (message.kind, message.chatId) of
    (ChatGroup, Just groupId)
      | not (null nodes) -> do
          normalizedNodes <- traverse (normalizeQQForwardNode driver) nodes
          response <- sendAction driver (Aeson.object
            [ "action" Aeson..= Aeson.String "send_group_forward_msg"
            , "params" Aeson..= Aeson.object
                [ "group_id" Aeson..= groupId
                , "messages" Aeson..= normalizedNodes
                ]
            ])
          qqMessageIdResult "send_group_forward_msg" response
      | otherwise -> pure (Left "QQ merged forward requires at least one message node.")
    _ -> pure (Left "QQ merged forward is currently available for group messages only.")

normalizeQQForwardNode
  :: (IOE :> es, FileSystem.FileSystem :> es, Media.Media :> es)
  => QQDriver
  -> Aeson.Value
  -> Eff es Aeson.Value
normalizeQQForwardNode driver = \case
  Aeson.Array values ->
    Aeson.Array . fromList <$> traverse (normalizeQQForwardNode driver) (toList values)
  Aeson.Object object -> do
    normalized <- traverse (normalizeQQForwardNode driver) object
    case (KeyMap.lookup "type" normalized, KeyMap.lookup "data" normalized) of
      (Just (Aeson.String "image"), Just (Aeson.Object imageData)) -> do
        let fileRef = KeyMap.lookup "file" imageData >>= valueText
        case fileRef of
          Nothing -> pure (Aeson.Object normalized)
          Just ref -> do
            file <- qqImageFile ref
            pure (Aeson.Object (KeyMap.insert "data" (Aeson.Object (KeyMap.insert "file" (Aeson.String file) imageData)) normalized))
      _ -> pure (Aeson.Object normalized)
  value -> pure value
  where
    valueText (Aeson.String value) = Just value
    valueText _ = Nothing

-- | Send a reply that mentions a QQ user where the platform supports it.
mentionUserQQ
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, FileSystem.FileSystem :> es, Media.Media :> es)
  => QQDriver
  -> IncomingMessage
  -> Text
  -> Text
  -> Eff es (Either Text MessageId)
mentionUserQQ driver message userId body =
  case (message.kind, message.chatId, message.senderId) of
    (ChatGroup, Just groupId, _)
      | Just numericUserId <- parseIntegerUserId userId -> do
        qqMessage <- mentionMessage message numericUserId body
        response <- sendAction driver (Aeson.object
          [ "action" Aeson..= Aeson.String "send_group_msg"
          , "params" Aeson..= Aeson.object
              [ "group_id" Aeson..= groupId
              , "message" Aeson..= qqMessage
              ]
          ])
        case responseMessageId response of
          Just messageId -> pure (Right (integerMessageId messageId))
          Nothing -> do
            logWarning [i|QQ group mention returned no message_id: #{qqResponseSummary response.data_}|]
            pure (Left (qqMalformedMessageResponseText "send_group_msg"))
    (ChatPrivate, _, Just rawUserId)
      | Just userId_ <- parseIntegerUserId rawUserId -> do
      qqMessage <- replyMessage message body
      response <- sendAction driver (Aeson.object
        [ "action" Aeson..= Aeson.String "send_private_msg"
        , "params" Aeson..= Aeson.object
            [ "user_id" Aeson..= userId_
            , "message" Aeson..= qqMessage
            ]
        ])
      case responseMessageId response of
        Just messageId -> pure (Right (integerMessageId messageId))
        Nothing -> do
          logWarning [i|QQ private mention returned no message_id: #{qqResponseSummary response.data_}|]
          pure (Left (qqMalformedMessageResponseText "send_private_msg"))
    _ -> do
      logWarning "QQ mention was requested but the target chat has neither a group id nor a private sender id; nothing was sent."
      pure (Left "QQ mention reply requires a QQ group id or private sender id.")

-- | Send a file segment through OneBot without requiring a shared filesystem.
uploadFileQQ
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, Process :> es, FileSystem.FileSystem :> es)
  => QQDriver
  -> IncomingMessage
  -> FilePath
  -> Maybe Text
  -> Eff es (Either Text MessageId)
uploadFileQQ driver message path fileName =
  case (message.kind, message.chatId, message.senderId) of
    (ChatGroup, Just groupId, _) -> do
      fileRef <- localFileRef path
      response <- sendFileMessage driver "send_group_msg"
        [ "group_id" Aeson..= groupId
        , "message" Aeson..= fileMessage path fileName fileRef
        ]
      qqMessageIdResult "send_group_msg" response
    (ChatPrivate, _, Just rawUserId)
      | Just userId <- parseIntegerUserId rawUserId -> do
      fileRef <- localFileRef path
      response <- sendFileMessage driver "send_private_msg"
        [ "user_id" Aeson..= userId
        , "message" Aeson..= fileMessage path fileName fileRef
        ]
      qqMessageIdResult "send_private_msg" response
    _ ->
      pure (Left "QQ file upload requires a QQ group or private chat with a known target.")

-- | Send an audio record segment through OneBot, falling back to file
-- upload for local files if the adapter rejects record sending.
replyAudioQQ
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, Process :> es, FileSystem.FileSystem :> es)
  => QQDriver
  -> IncomingMessage
  -> Text
  -> Maybe Text
  -> Eff es (Either Text MessageId)
replyAudioQQ driver message audioRef caption =
  case (message.kind, message.chatId, message.senderId) of
    (ChatGroup, Just groupId, _) -> do
      preparedRef <- prepareQQAudio audioRef
      qqMessage <- audioMessage preparedRef caption
      response <- sendAudioMessage driver "send_group_msg"
        [ "group_id" Aeson..= groupId
        , "message" Aeson..= qqMessage
        ]
      audioResponseOrFallback preparedRef response "send_group_msg"
    (ChatPrivate, _, Just rawUserId)
      | Just userId <- parseIntegerUserId rawUserId -> do
      preparedRef <- prepareQQAudio audioRef
      qqMessage <- audioMessage preparedRef caption
      response <- sendAudioMessage driver "send_private_msg"
        [ "user_id" Aeson..= userId
        , "message" Aeson..= qqMessage
        ]
      audioResponseOrFallback preparedRef response "send_private_msg"
    _ ->
      pure (Left "QQ audio reply requires a QQ group or private chat with a known target.")
  where
    audioResponseOrFallback preparedRef response action
      | actionSucceeded response =
          qqMessageIdResult action response
      | Just path <- localAudioPath preparedRef =
          uploadFileQQ driver message path Nothing
      | otherwise =
          pure (Left (qqUploadFailureText action response))

prepareQQAudio
  :: (IOE :> es, Process :> es)
  => Text
  -> Eff es Text
prepareQQAudio ref =
  case localAudioPath ref of
    Nothing -> pure ref
    Just source -> do
      let target = source <> ".qq.ogg"
      result <- readCreateProcessWithExitCode
        (proc "ffmpeg" ["-y", "-i", source, "-vn", "-c:a", "libopus", "-b:a", "32k", target])
        ""
      pure case result of
        (Exit.ExitSuccess, _, _) -> "file://" <> Text.pack target
        _ -> ref

sendFileMessage
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> Text
  -> [Aeson.Pair]
  -> Eff es ActionResponse
sendFileMessage driver action params =
  sendAction driver (Aeson.object
    [ "action" Aeson..= Aeson.String action
    , "params" Aeson..= Aeson.object params
    ])

sendAudioMessage
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> Text
  -> [Aeson.Pair]
  -> Eff es ActionResponse
sendAudioMessage driver action params =
  sendAction driver (Aeson.object
    [ "action" Aeson..= Aeson.String action
    , "params" Aeson..= Aeson.object params
    ])

qqMessageIdResult :: Applicative f => Text -> ActionResponse -> f (Either Text MessageId)
qqMessageIdResult action response =
  if actionSucceeded response
    then pure (maybe (Left (qqMalformedMessageResponseText action)) (Right . integerMessageId) (responseMessageId response))
    else pure (Left (qqUploadFailureText action response))

fileMessage :: FilePath -> Maybe Text -> Text -> Aeson.Value
fileMessage path fileName file =
  Aeson.toJSON
    [ Aeson.object
        [ "type" Aeson..= Aeson.String "file"
        , "data" Aeson..= Aeson.object
            [ "file" Aeson..= file
            , "name" Aeson..= Driver.uploadFileName path fileName
            ]
        ]
    ]

qqUploadFailureText :: Text -> ActionResponse -> Text
qqUploadFailureText action response =
  [i|QQ #{action} failed: status=#{statusText}, retcode=#{retcodeText}, message=#{responseMessage}.|]
  where
    statusText = show response.status :: String
    retcodeText = show response.retcode :: String
    responseMessage = fromMaybe "" response.message

qqMalformedMessageResponseText :: Text -> Text
qqMalformedMessageResponseText action =
  [i|QQ #{action} returned a successful response without data.message_id.|]

responseMessageId :: ActionResponse -> Maybe Integer
responseMessageId response =
  response.data_ >>= \case
    Aeson.Object obj -> case KeyMap.lookup "message_id" obj of
      Just value -> Aeson.parseMaybe Aeson.parseJSON value
      Nothing    -> Nothing
    _ -> Nothing

-- | Delete a QQ message by OneBot message id.
deleteMessageQQ
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> IncomingMessage
  -> MessageId
  -> Eff es Bool
deleteMessageQQ driver _ messageId =
  case messageIdInteger messageId of
    Just rawMessageId -> do
      response <- sendAction driver (Aeson.object
        [ "action" Aeson..= Aeson.String "delete_msg"
        , "params" Aeson..= Aeson.object
            [ "message_id" Aeson..= rawMessageId
            ]
        ])
      let succeeded = actionSucceeded response
      unless succeeded $
        logWarning [i|#{qqUploadFailureText "delete_msg" response} message_id=#{rawMessageId}|]
      pure succeeded
    _ ->
      pure False

actionSucceeded :: ActionResponse -> Bool
actionSucceeded response =
  response.status == Just "ok" || response.retcode == Just 0

-- | Fetch message text and image references by QQ message id.
getMessageContentQQ
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, Media.Media :> es)
  => QQDriver
  -> Maybe Integer
  -> MessageId
  -> Eff es (Maybe ReferencedMessage)
getMessageContentQQ driver chatId messageId = do
  case messageIdInteger messageId of
    Nothing ->
      pure Nothing
    Just rawMessageId -> do
      response <- sendAction driver (Aeson.object
        [ "action" Aeson..= Aeson.String "get_msg"
        , "params" Aeson..= Aeson.object
            [ "message_id" Aeson..= rawMessageId
            ]
        ])
      case response.data_ of
        Nothing ->
          pure Nothing
        Just value ->
          traverse (normalizeReferencedFiles driver chatId <=< appendForwardedMessages driver (referencedMessageForwardSources value)) (referencedMessageFromValue driver.config.botQQ value)

stripQQReplyMention :: Maybe Aeson.Value -> Text -> Text
stripQQReplyMention message fallback =
  fromMaybe fallback (message >>= qqReplyMention)

qqReplyMention :: Aeson.Value -> Maybe Text
qqReplyMention (Aeson.Array segments) =
  case toList segments of
    reply : mention : rest
      | isJust (replySegmentId reply)
      , isJust (mentionSegmentId mention) ->
          Just (Text.strip (foldMap segmentText (reply : rest)))
    _ -> Nothing
qqReplyMention (Aeson.String text) = do
  (reply, afterReply) <- cqSegmentAtStart "reply" text
  guard (isJust (rawFieldValue "id" reply))
  (mention, remaining) <- cqSegmentAtStart "at" afterReply
  guard (isJust (rawMentionValue mention))
  pure (Text.strip (rawMessageText remaining))
qqReplyMention _ =
  Nothing

cqSegmentAtStart :: Text -> Text -> Maybe (Text, Text)
cqSegmentAtStart type_ text = do
  rest <- Text.stripPrefix ("[CQ:" <> type_ <> ",") text
  let (fields, suffix) = Text.breakOn "]" rest
  guard (not (Text.null suffix))
  pure (fields, Text.drop 1 suffix)

rawFieldValue :: Text -> Text -> Maybe Text
rawFieldValue name fields =
  Text.stripPrefix (name <> "=") =<< find (Text.isPrefixOf (name <> "=")) (Text.splitOn "," fields)

normalizeQQMessageFiles :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, Media.Media :> es) => QQDriver -> IncomingMessage -> Eff es IncomingMessage
normalizeQQMessageFiles driver message = do
  files <- traverse (normalizeQQFile driver message.chatId) message.files
  pure IncomingMessage
    { eventKind = message.eventKind
    , platform = message.platform
    , kind = message.kind
    , chatId = message.chatId
    , chatAliases = message.chatAliases
    , digest = message.digest
    , senderId = message.senderId
    , senderUsername = message.senderUsername
    , messageId = message.messageId
    , replyToMessageId = message.replyToMessageId
    , mentions = message.mentions
    , mentionUsernames = message.mentionUsernames
    , imageUrls = message.imageUrls
    , files
    , text = message.text
    , raw = message.raw
    }

-- | Expand a directly received QQ merged-forward message before it reaches
-- the agent. Reply lookups use the same expansion path below, but a direct
-- forward arrives as a normal message event and otherwise only exposes the
-- placeholder card to the model.
expandIncomingForwardedMessage
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> IncomingMessage
  -> Eff es IncomingMessage
expandIncomingForwardedMessage driver message = do
  let sources = incomingForwardSources message.raw
  if null sources
    then pure message
    else do
      forwarded <- foldMapM (expandForwardedSource driver Set.empty) sources
      let updatedMessage :: IncomingMessage
          updatedMessage = message
            { text = joinMessageTexts [message.text, forwarded.text]
            , imageUrls = message.imageUrls <> forwarded.imageUrls
            , files = message.files <> forwarded.files
            }
      pure updatedMessage

incomingForwardSources :: Aeson.Value -> [ForwardedSource]
incomingForwardSources raw =
  maybe [] messageForwardSources (join (Aeson.parseMaybe messageField raw))
  where
    messageField = Aeson.withObject "QQ incoming message" (Aeson..:? "message")

normalizeReferencedFiles :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, Media.Media :> es) => QQDriver -> Maybe Integer -> ReferencedMessage -> Eff es ReferencedMessage
normalizeReferencedFiles driver chatId message = do
  files <- traverse (normalizeQQFile driver chatId) message.files
  pure ReferencedMessage
    { messageId = message.messageId
    , senderDisplayName = message.senderDisplayName
    , senderIdentifier = message.senderIdentifier
    , senderIsBot = message.senderIsBot
    , text = message.text
    , imageUrls = message.imageUrls
    , files
    }

normalizeQQFile
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, Media.Media :> es)
  => QQDriver
  -> Maybe Integer
  -> MessageFile
  -> Eff es MessageFile
normalizeQQFile driver chatId file =
  case (chatId, Text.stripPrefix qqFileRefPrefix file.ref) of
    (Just groupId, Just fileId) -> do
      cached <- Media.platformMediaRef "qq" (show groupId) fileId
      case cached of
        Just ref ->
          pure MessageFile{name = file.name, ref}
        Nothing -> do
          -- 合并转发或直接引用群文件时若只有 file_id 缺直链，直接向 OneBot 补拉群文件 URL 并缓存。
          response <- sendAction driver (Aeson.object
            [ "action" Aeson..= Aeson.String "get_group_file_url"
            , "params" Aeson..= Aeson.object
                [ "group_id" Aeson..= groupId
                , "file_id" Aeson..= fileId
                ]
            ])
          case response.data_ >>= groupFileUrl of
            Just url -> do
              normRef <- Media.normalizeMediaRef url
              pure MessageFile{name = file.name, ref = normRef}
            Nothing ->
              pure file
    _ ->
      pure file

appendForwardedMessages
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> [ForwardedSource]
  -> ReferencedMessage
  -> Eff es ReferencedMessage
appendForwardedMessages driver sources referenced = do
  forwarded <- foldMapM (expandForwardedSource driver Set.empty) sources
  pure ReferencedMessage
    { messageId = referenced.messageId
    , senderDisplayName = referenced.senderDisplayName
    , senderIdentifier = referenced.senderIdentifier
    , senderIsBot = referenced.senderIsBot
    , text = joinMessageTexts [referenced.text, forwarded.text]
    , imageUrls = referenced.imageUrls <> forwarded.imageUrls
    , files = referenced.files <> forwarded.files
    }

expandForwardedSource
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> Set.Set Text
  -> ForwardedSource
  -> Eff es ForwardedContent
expandForwardedSource driver seen source =
  wrapForwardedContent <$> case source of
    ForwardedInline forwardId content
      | maybe False (`Set.member` seen) forwardId ->
          pure mempty
      | otherwise ->
          expandForwardedValue driver (maybe seen (`Set.insert` seen) forwardId) content
    ForwardedReference forwardId
      | forwardId `Set.member` seen ->
          pure mempty
      | otherwise -> do
          response <- sendAction driver (Aeson.object
            [ "action" Aeson..= Aeson.String "get_forward_msg"
            , "params" Aeson..= Aeson.object
                [ "id" Aeson..= forwardId
                ]
            ])
          maybe (pure mempty) (expandForwardedValue driver (Set.insert forwardId seen)) response.data_

expandForwardedValue
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> Set.Set Text
  -> Aeson.Value
  -> Eff es ForwardedContent
expandForwardedValue driver seen value =
  foldMapM expandNode (forwardedMessageNodes value)
  where
    expandNode node = do
      nested <- foldMapM (expandForwardedSource driver seen) node.sources
      pure (node.content <> nested)

-- | Fetch platform-provided QQ group member information.
getGroupMemberInfo
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> Integer
  -> Integer
  -> Eff es (Maybe Aeson.Value)
getGroupMemberInfo driver groupId userId =
  (.data_) <$> sendAction driver (Aeson.object
    [ "action" Aeson..= Aeson.String "get_group_member_info"
    , "params" Aeson..= Aeson.object
        [ "group_id" Aeson..= groupId
        , "user_id" Aeson..= userId
        , "no_cache" Aeson..= False
        ]
    ])

-- | Fetch platform-provided QQ group member list.
getGroupMemberList
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> Integer
  -> Eff es (Maybe Aeson.Value)
getGroupMemberList driver groupId =
  (.data_) <$> sendAction driver (Aeson.object
    [ "action" Aeson..= Aeson.String "get_group_member_list"
    , "params" Aeson..= Aeson.object
        [ "group_id" Aeson..= groupId
        , "no_cache" Aeson..= False
        ]
    ])

-- | Set a QQ group member's special title through OneBot.
setGroupMemberTitleQQ
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> IncomingMessage
  -> Text
  -> Text
  -> Eff es Bool
setGroupMemberTitleQQ driver message userId title =
  case (message.kind, message.chatId) of
    (ChatGroup, Just groupId)
      | Just numericUserId <- parseIntegerUserId userId -> do
      response <- sendAction driver (Aeson.object
        [ "action" Aeson..= Aeson.String "set_group_special_title"
        , "params" Aeson..= Aeson.object
            [ "group_id" Aeson..= groupId
            , "user_id" Aeson..= numericUserId
            , "special_title" Aeson..= title
            , "duration" Aeson..= (-1 :: Integer)
            ]
        ])
      pure (actionSucceeded response)
    _ ->
      pure False

-- | Return a stable QQ avatar URL for a user id.
getUserAvatar :: Integer -> Aeson.Value
getUserAvatar userId =
  Aeson.object
    [ "platform" Aeson..= ("qq" :: Text)
    , "user_id" Aeson..= userId
    , "avatar_url" Aeson..= qqAvatarUrl userId
    ]

qqAvatarUrl :: Integer -> Text
qqAvatarUrl userId =
  [i|https://q.qlogo.cn/g?b=qq&nk=#{userId}&s=640|]

parseIntegerUserId :: Text -> Maybe Integer
parseIntegerUserId raw =
  case reads (Text.unpack (Text.strip raw)) of
    [(userId, "")] ->
      Just userId
    _ ->
      Nothing

referencedMessageFromValue :: Maybe Integer -> Aeson.Value -> Maybe ReferencedMessage
referencedMessageFromValue botQQ = Aeson.parseMaybe $
  Aeson.withObject "ReferencedMessage" $ \o -> do
    rawMessageId <- o Aeson..:? "message_id"
    message <- o Aeson..:? "message"
    rawMessage <- o Aeson..:? "raw_message"
    sender <- o Aeson..:? "sender"
    let messageId = integerMessageId <$> (rawMessageId :: Maybe Integer)
    let text = fromMaybe "" ((message >>= messageText) <|> rawMessage)
    let imageUrls = maybe [] messageImageUrls message
    let files = maybe [] messageFiles message
    let senderDisplayName = sender >>= qqSenderDisplayName
    let senderIdentifier = sender >>= qqSenderIdentifier
    let senderIsBot = senderIdentifier == (show <$> botQQ)
    pure ReferencedMessage{..}

qqSenderDisplayName :: Aeson.Value -> Maybe Text
qqSenderDisplayName = Aeson.parseMaybe $
  Aeson.withObject "QQSender" $ \o -> do
    nickname <- o Aeson..:? "nickname"
    card <- o Aeson..:? "card"
    maybe (fail "QQ sender has no display name") pure (nonEmptyText card <|> nonEmptyText nickname)

qqSenderIdentifier :: Aeson.Value -> Maybe Text
qqSenderIdentifier = Aeson.parseMaybe $
  Aeson.withObject "QQSender" $ \o -> do
    userId <- o Aeson..: "user_id"
    pure (show (userId :: Integer))

nonEmptyText :: Maybe Text -> Maybe Text
nonEmptyText value =
  Text.strip <$> value >>= \text ->
    text <$ guard (not (Text.null text))

replyMessage :: (IOE :> es, FileSystem.FileSystem :> es, Media.Media :> es) => IncomingMessage -> Text -> Eff es Aeson.Value
replyMessage message body =
  Aeson.toJSON <$> maybe textOnly withReply message.messageId
  where
    text = Chat.renderReplyBody body
    imageUrls = Chat.replyImageUrls body
    textOnly =
      replyContent text imageUrls
    withReply messageId =
      ( [ Aeson.object
            [ "type" Aeson..= Aeson.String "reply"
            , "data" Aeson..= Aeson.object
                [ "id" Aeson..= messageIdText messageId
                ]
            ]
        ] <>
      ) <$> replyContent text imageUrls

mentionMessage :: (IOE :> es, FileSystem.FileSystem :> es, Media.Media :> es) => IncomingMessage -> Integer -> Text -> Eff es Aeson.Value
mentionMessage message userId body =
  Aeson.toJSON <$> maybe mentionOnly withReply message.messageId
  where
    text = Chat.renderReplyBody body
    mentionOnly =
      pure (mentionContent userId text)
    withReply messageId =
      pure
        ( [ Aeson.object
              [ "type" Aeson..= Aeson.String "reply"
              , "data" Aeson..= Aeson.object
                  [ "id" Aeson..= messageIdText messageId
                  ]
              ]
          ] <> mentionContent userId text
        )

mentionContent :: Integer -> Text -> [Aeson.Value]
mentionContent userId body =
  [ Aeson.object
      [ "type" Aeson..= Aeson.String "at"
      , "data" Aeson..= Aeson.object
          [ "qq" Aeson..= userId
          ]
      ]
  , Aeson.object
      [ "type" Aeson..= Aeson.String "text"
      , "data" Aeson..= Aeson.object
          [ "text" Aeson..= (" " <> body)
          ]
      ]
  ]

replyContent :: (IOE :> es, FileSystem.FileSystem :> es, Media.Media :> es) => Text -> [Text] -> Eff es [Aeson.Value]
replyContent body imageUrls = do
  imageSegments <- traverse imageSegment imageUrls
  pure $
    [ textSegment body | not (Text.null body) ]
      <> imageSegments

audioMessage :: (IOE :> es, FileSystem.FileSystem :> es) => Text -> Maybe Text -> Eff es Aeson.Value
audioMessage audioRef caption =
  Aeson.toJSON <$> audioContent audioRef caption

audioContent :: (IOE :> es, FileSystem.FileSystem :> es) => Text -> Maybe Text -> Eff es [Aeson.Value]
audioContent audioRef caption = do
  record <- recordSegment audioRef
  pure $
    maybe [] (\text -> [textSegment text | not (Text.null (Text.strip text))]) caption
      <> [record]

recordSegment :: (IOE :> es, FileSystem.FileSystem :> es) => Text -> Eff es Aeson.Value
recordSegment ref =
  recordSegmentValue <$> qqAudioFile ref

recordSegmentValue :: Text -> Aeson.Value
recordSegmentValue file =
  Aeson.object
    [ "type" Aeson..= Aeson.String "record"
    , "data" Aeson..= Aeson.object
        [ "file" Aeson..= file
        ]
    ]

textSegment :: Text -> Aeson.Value
textSegment body =
  Aeson.object
    [ "type" Aeson..= Aeson.String "text"
    , "data" Aeson..= Aeson.object
        [ "text" Aeson..= body
        ]
    ]

imageSegment :: (IOE :> es, FileSystem.FileSystem :> es, Media.Media :> es) => Text -> Eff es Aeson.Value
imageSegment url =
  imageSegmentValue <$> qqImageFile url

imageSegmentValue :: Text -> Aeson.Value
imageSegmentValue file =
  Aeson.object
    [ "type" Aeson..= Aeson.String "image"
    , "data" Aeson..= Aeson.object
        [ "file" Aeson..= file
        ]
    ]

qqImageFile :: (IOE :> es, FileSystem.FileSystem :> es, Media.Media :> es) => Text -> Eff es Text
qqImageFile url =
  qqPublicImageRef url

qqPublicImageRef :: (IOE :> es, FileSystem.FileSystem :> es, Media.Media :> es) => Text -> Eff es Text
qqPublicImageRef url =
  case mediaRef url of
    Nothing -> pure url
    Just ref -> Media.localMediaPath ref >>= maybe (Media.publicMediaRef ref) localFileRef

mediaRef :: Text -> Maybe Text
mediaRef ref =
  let stripped = Text.strip ref
  in stripped <$ guard ("media:" `Text.isPrefixOf` stripped)

qqAudioFile :: (IOE :> es, FileSystem.FileSystem :> es) => Text -> Eff es Text
qqAudioFile ref =
  case localAudioPath ref of
    Just path ->
      localFileRef path
    Nothing ->
      pure (fromMaybe ref (dataAudioBase64 ref))

localAudioPath :: Text -> Maybe FilePath
localAudioPath ref =
  let stripped = Text.strip ref
  in case Text.stripPrefix "file://" stripped of
    Just path ->
      Just (Text.unpack path)
    Nothing
      | isLocalPathRef stripped ->
          Just (Text.unpack stripped)
      | otherwise ->
          Nothing

isLocalPathRef :: Text -> Bool
isLocalPathRef ref =
  "/" `Text.isPrefixOf` ref || "./" `Text.isPrefixOf` ref || "../" `Text.isPrefixOf` ref

dataAudioBase64 :: Text -> Maybe Text
dataAudioBase64 ref = do
  rest <- Text.stripPrefix "data:audio/" (Text.strip ref)
  let (_, encodedWithMarker) = Text.breakOn ";base64," rest
  encoded <- Text.stripPrefix ";base64," encodedWithMarker
  pure ("base64://" <> encoded)

localFileRef :: (IOE :> es, FileSystem.FileSystem :> es) => FilePath -> Eff es Text
localFileRef path =
  base64FileRef <$> FileSystemByteString.readFile path

base64FileRef :: ByteString -> Text
base64FileRef =
  ("base64://" <>) . TextEncoding.decodeUtf8 . Base64.encode

-- | Raw OneBot event fields needed by the message parser.
data Event = Event
  { time        :: !(Maybe Integer)
  , selfId      :: !(Maybe Integer)
  , postType    :: !Text
  , messageType :: !(Maybe Text)
  , subType     :: !(Maybe Text)
  , messageId   :: !(Maybe Integer)
  , userId      :: !(Maybe Integer)
  , groupId     :: !(Maybe Integer)
  , message     :: !(Maybe Aeson.Value)
  , rawMessage  :: !(Maybe Text)
  , sender      :: !(Maybe Aeson.Value)
  , rawEvent    :: !Aeson.Value
  }
  deriving (Show)

data GroupUpload = GroupUpload
  { groupId :: !Integer
  , fileId :: !Text
  , fileName :: !Text
  , busId :: !Integer
  }

instance Aeson.FromJSON Event where
  parseJSON rawEvent = Aeson.withObject "OneBotEvent" parse rawEvent
    where
      parse o = do
        time <- o Aeson..:? "time"
        selfId <- o Aeson..:? "self_id"
        postType <- o Aeson..: "post_type"
        messageType <- o Aeson..:? "message_type"
        subType <- o Aeson..:? "sub_type"
        messageId <- o Aeson..:? "message_id"
        userId <- o Aeson..:? "user_id"
        groupId <- o Aeson..:? "group_id"
        message <- o Aeson..:? "message"
        rawMessage <- o Aeson..:? "raw_message"
        sender <- o Aeson..:? "sender"
        pure Event{..}

eventToIncomingMessage :: Event -> Maybe IncomingMessage
eventToIncomingMessage =
  eventToIncomingMessageWith defaultMessageConfig

groupUpload :: Event -> Maybe GroupUpload
groupUpload event =
  Aeson.parseMaybe parse event.rawEvent
  where
    parse = Aeson.withObject "QQ group upload" \o -> do
      postType <- o Aeson..: "post_type"
      noticeType <- o Aeson..: "notice_type"
      guard (postType == ("notice" :: Text) && noticeType == ("group_upload" :: Text))
      groupId <- o Aeson..: "group_id"
      file <- o Aeson..: "file"
      Aeson.withObject "QQ group upload file" (\f -> do
        fileId <- f Aeson..: "id"
        fileName <- f Aeson..: "name"
        busId <- f Aeson..: "busid"
        pure GroupUpload{groupId, fileId, fileName, busId}) file

cacheGroupUpload
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es, Media.Media :> es)
  => QQDriver
  -> GroupUpload
  -> Eff es ()
cacheGroupUpload driver upload = do
  response <- sendAction driver (Aeson.object
    [ "action" Aeson..= Aeson.String "get_group_file_url"
    , "params" Aeson..= Aeson.object
        [ "group_id" Aeson..= upload.groupId
        , "file_id" Aeson..= upload.fileId
        , "busid" Aeson..= upload.busId
        ]
    ])
  case response.data_ >>= groupFileUrl of
    Nothing ->
      let name = upload.fileName
      in logInfo [i|QQ group file URL unavailable: #{name}|]
    Just url -> do
      cachedRef <- Media.normalizeMediaRef url
      when ("media:" `Text.isPrefixOf` Text.strip cachedRef) $
        Media.storePlatformMediaRef "qq" (show upload.groupId) cachedRef upload.fileId

groupFileUrl :: Aeson.Value -> Maybe Text
groupFileUrl =
  Aeson.parseMaybe (Aeson.withObject "QQ group file URL" (Aeson..: "url"))

-- | OneBot requests that invite this bot into a new conversation.
invitationAction :: Event -> Maybe Aeson.Value
invitationAction event
  | event.postType /= "request" = Nothing
  | otherwise =
      Aeson.parseMaybe (Aeson.withObject "QQ invitation" \o -> do
        requestType <- o Aeson..: "request_type" :: Aeson.Parser Text
        flag <- o Aeson..: "flag" :: Aeson.Parser Text
        case requestType of
          "friend" ->
            pure (Aeson.object
              [ "action" Aeson..= ("set_friend_add_request" :: Text)
              , "params" Aeson..= Aeson.object
                  [ "flag" Aeson..= (flag :: Text)
                  , "approve" Aeson..= True
                  ]
              ])
          "group" -> do
            subType <- o Aeson..: "sub_type"
            guard (subType == ("invite" :: Text))
            pure (Aeson.object
              [ "action" Aeson..= ("set_group_add_request" :: Text)
              , "params" Aeson..= Aeson.object
                  [ "flag" Aeson..= flag
                  , "sub_type" Aeson..= subType
                  , "approve" Aeson..= True
                  ]
              ])
          _ -> empty) event.rawEvent

acceptInvitation
  :: (IOE :> es, KatipE :> es, Timeout :> es, Concurrent :> es)
  => QQDriver
  -> Aeson.Value
  -> Eff es ()
acceptInvitation driver action = do
  response <- sendAction driver action
  case response.status of
    Just "ok" -> logInfo "Accepted QQ invitation"
    _ ->
      let ActionResponse{message = failure} = response
      in logWarning [i|Failed to accept QQ invitation: #{fromMaybe "unknown error" failure}|]

isHeartbeatEvent :: Event -> Bool
isHeartbeatEvent event =
  event.postType == "meta_event"
    && case event.rawEvent of
      Aeson.Object obj ->
        KeyMap.lookup "meta_event_type" obj == Just (Aeson.String "heartbeat")
      _ ->
        False

eventToIncomingMessageWith :: Config -> Event -> Maybe IncomingMessage
eventToIncomingMessageWith cfg event
  | isRecallEvent event = do
      recalledMessageId <- integerMessageId <$> event.messageId
      pure IncomingMessage
        { eventKind = IncomingMessageDeleted
        , platform = PlatformQQ
        , kind = maybe ChatPrivate (const ChatGroup) event.groupId
        , chatId = event.groupId <|> event.userId
        , chatAliases = []
        , digest = qqMessageDigest cfg event
        , senderId = show <$> event.userId
        , senderUsername = event.sender >>= qqSenderDisplayName
        , messageId = Just recalledMessageId
        , replyToMessageId = Nothing
        , mentions = []
        , mentionUsernames = []
        , imageUrls = []
        , files = []
        , text = ""
        , raw = event.rawEvent
        }
  | isPokeEvent cfg event =
      Just IncomingMessage
        { eventKind = IncomingMessageCreated
        , platform = PlatformQQ
        , kind = maybe ChatPrivate (const ChatGroup) event.groupId
        , chatId = event.groupId <|> event.userId
        , chatAliases = []
        , digest = (qqMessageDigest cfg event){mentionsBot = True}
        , senderId = show <$> event.userId
        , senderUsername = event.sender >>= qqSenderDisplayName
        , messageId = Nothing
        , replyToMessageId = Nothing
        , mentions = maybe [] (pure . show) (event.selfId <|> cfg.botQQ)
        , mentionUsernames = []
        , imageUrls = []
        , files = []
        , text = "[QQ戳一戳事件] 对方刚刚戳了你一下。结合当前聊天自然回应，不要复用固定句式，也不要解释这是系统提示。"
        , raw = event.rawEvent
        }
  | event.postType /= "message" = Nothing
  | isSelfMessage event = Nothing
  | otherwise = Just IncomingMessage
      { eventKind = IncomingMessageCreated
      , platform  = PlatformQQ
      , kind      = oneBotChatKind event.messageType
      , chatId    = event.groupId <|> event.userId
      , chatAliases = []
      , digest = qqMessageDigest cfg event
      , senderId  = Text.pack . show <$> event.userId
      , senderUsername = event.sender >>= qqSenderDisplayName
      , messageId = integerMessageId <$> event.messageId
      , replyToMessageId = integerMessageId <$> (event.message >>= replySegmentMessageId)
      , mentions  = eventMentionIds event
      , mentionUsernames = []
      , imageUrls = maybe [] messageImageUrls event.message
      , files = maybe [] messageFiles event.message
      , text      = stripQQReplyMention event.message (fromMaybe "" ((event.message >>= messageText) <|> event.rawMessage))
      , raw       = event.rawEvent
      }

isRecallEvent :: Event -> Bool
isRecallEvent event =
  event.postType == "notice"
    && Aeson.parseMaybe
      (Aeson.withObject "QQ recall event" (Aeson..: "notice_type"))
      event.rawEvent
      `elem` [Just ("group_recall" :: Text), Just "friend_recall"]

isPokeEvent :: Config -> Event -> Bool
isPokeEvent cfg event =
  event.postType == "notice"
    && isJust do
      expectedBotId <- event.selfId <|> cfg.botQQ
      targetId <- Aeson.parseMaybe parseTarget event.rawEvent
      guard (targetId == expectedBotId)
  where
    parseTarget = Aeson.withObject "QQ poke event" \o -> do
      noticeType <- o Aeson..: "notice_type"
      subType <- o Aeson..: "sub_type"
      guard (noticeType == ("notify" :: Text) && subType == ("poke" :: Text))
      o Aeson..: "target_id"

defaultMessageConfig :: Config
defaultMessageConfig =
  Config
    { host = ""
    , port = 0
    , path = ""
    , token = Nothing
    , botQQ = Nothing
    , allowedGroups = []
    , allowedUsers = []
    , allowAllGroups = True
    , allowAllPrivate = True
    , blockedGroups = []
    , blockedUsers = []
    , superusers = []
    }

qqMessageDigest :: Config -> Event -> MessageDigest
qqMessageDigest cfg event =
  MessageDigest
    { chatIsAllowed = chatAllowed
    , senderIsAllowed = senderAllowed
    , senderIsSuperuser = senderSuperuser
    , mentionsBot = maybe False ((`elem` eventMentionIds event) . show) cfg.botQQ
    , botId = Text.pack . show <$> (event.selfId <|> cfg.botQQ)
    }
  where
    chatAllowed =
      case event.groupId of
        Just groupId
          | groupId `elem` cfg.blockedGroups -> False
          | cfg.allowAllGroups -> True
          | groupId `elem` cfg.allowedGroups -> True
          | otherwise -> False
        Nothing ->
          case event.userId of
            Just userId
              | userId `elem` cfg.blockedUsers -> False
              | cfg.allowAllPrivate -> True
              | userId `elem` cfg.allowedUsers || userId `elem` cfg.superusers -> True
              | otherwise -> False
            Nothing -> False
    senderAllowed =
      isPrivateMessage
        || maybe False (\userId -> userId `elem` cfg.allowedUsers || userId `elem` cfg.superusers) event.userId
    isPrivateMessage =
      event.postType == "message" && event.messageType == Just "private" && isJust event.userId
    senderSuperuser =
      maybe False (`elem` cfg.superusers) event.userId

isSelfMessage :: Event -> Bool
isSelfMessage event =
  isJust do
    selfId <- event.selfId
    userId <- event.userId
    guard (selfId == userId)

oneBotChatKind :: Maybe Text -> ChatKind
oneBotChatKind = \case
  Just "private" -> ChatPrivate
  Just "group"   -> ChatGroup
  Just other     -> ChatUnknown other
  Nothing        -> ChatUnknown "unknown"

messageText :: Aeson.Value -> Maybe Text
messageText = \case
  Aeson.String text -> Just (Text.strip (rawMessageText text))
  Aeson.Array segments -> Just (Text.strip (foldMap segmentText segments))
  _ -> Nothing

messageImageUrls :: Aeson.Value -> [Text]
messageImageUrls = \case
  Aeson.Array segments ->
    mapMaybe imageSegmentUrl (toList segments) <> mapMaybe mfaceSegmentUrl (toList segments)
  _ -> []

-- | QQ 表情包（mface）本质是图片：把 url 带上，视觉管线才看得见内容。
mfaceSegmentUrl :: Aeson.Value -> Maybe Text
mfaceSegmentUrl = \case
  Aeson.Object obj
    | Just (Aeson.String "mface") <- KeyMap.lookup "type" obj
    , Just (Aeson.Object data_) <- KeyMap.lookup "data" obj
    , Just (Aeson.String url) <- KeyMap.lookup "url" data_ ->
        Just url
  _ -> Nothing

-- | QQ 内置表情 id → emoji。只覆盖常用的一批，其余给通用占位。
qqFaceEmoji :: Int -> Text
qqFaceEmoji faceId = case faceId of
  0 -> "[微笑]"; 1 -> "[撇嘴]"; 2 -> "[色]"; 3 -> "[发呆]"; 4 -> "[得意]"
  5 -> "[流泪]"; 6 -> "[害羞]"; 7 -> "[闭嘴]"; 8 -> "[睡]"; 9 -> "[大哭]"
  10 -> "[尴尬]"; 11 -> "[发怒]"; 12 -> "[调皮]"; 13 -> "[呲牙]"; 14 -> "[惊讶]"
  15 -> "[难过]"; 16 -> "[酷]"; 17 -> "[冷汗]"; 18 -> "[抓狂]"; 19 -> "[吐]"
  20 -> "[偷笑]"; 21 -> "[可爱]"; 22 -> "[白眼]"; 23 -> "[傲慢]"; 24 -> "[饥饿]"
  25 -> "[困]"; 26 -> "[惊恐]"; 27 -> "[流汗]"; 28 -> "[憨笑]"; 29 -> "[悠闲]"
  30 -> "[奋斗]"; 31 -> "[咒骂]"; 32 -> "[疑问]"; 33 -> "[嘘]"; 34 -> "[晕]"
  35 -> "[折磨]"; 36 -> "[衰]"; 37 -> "[骷髅]"; 38 -> "[敲打]"; 39 -> "[再见]"
  96 -> "[鼓掌]"; 97 -> "[擦汗]"; 98 -> "[抠鼻]"; 99 -> "[坏笑]"; 101 -> "[鄙视]"
  102 -> "[委屈]"; 103 -> "[快哭了]"; 104 -> "[阴险]"; 105 -> "[亲亲]"; 106 -> "[可怜]"
  178 -> "[强]"; 179 -> "[弱]"; 180 -> "[握手]"; 181 -> "[胜利]"; 182 -> "[抱拳]"
  187 -> "[赞]"; 188 -> "[踩]"; 190 -> "[礼物]"; 192 -> "[抱抱]"
  _ -> "[表情]"

messageFiles :: Aeson.Value -> [MessageFile]
messageFiles = \case
  Aeson.Array segments -> mapMaybe fileSegment (toList segments)
  _ -> []

fileSegment :: Aeson.Value -> Maybe MessageFile
fileSegment = Aeson.parseMaybe $
  Aeson.withObject "QQ file segment" \o -> do
    type_ <- o Aeson..: "type"
    guard (type_ `elem` (["file", "record"] :: [Text]))
    data_ <- o Aeson..: "data"
    Aeson.withObject "QQ file data" (\file -> do
      fileRef <- file Aeson..:? "file"
      name <- file Aeson..:? "name"
      url <- file Aeson..:? "url"
      fileId <- file Aeson..:? "file_id"
      let fallbackName = if type_ == "record" then "audio" else fromMaybe "file" fileRef
          name' = fromMaybe fallbackName name
          platformRef = if type_ == "record" then fileRef else ((qqFileRefPrefix <>) <$> fileId) <|> fileRef
          ref = fromMaybe name' (url <|> platformRef)
      pure MessageFile{name = name', ref}) data_

qqFileRefPrefix :: Text
qqFileRefPrefix = "qq-file:"

data ForwardedContent = ForwardedContent
  { text :: !Text
  , imageUrls :: ![Text]
  , files :: ![MessageFile]
  }

instance Semigroup ForwardedContent where
  left <> right =
    ForwardedContent
      { text = joinMessageTexts [left.text, right.text]
      , imageUrls = left.imageUrls <> right.imageUrls
      , files = left.files <> right.files
      }

instance Monoid ForwardedContent where
  mempty = ForwardedContent "" [] []

data ForwardedSource
  = ForwardedInline !(Maybe Text) !Aeson.Value
  | ForwardedReference !Text

data ForwardedNode = ForwardedNode
  { content :: !ForwardedContent
  , sources :: ![ForwardedSource]
  }

referencedMessageForwardSources :: Aeson.Value -> [ForwardedSource]
referencedMessageForwardSources =
  Aeson.parseMaybe (Aeson.withObject "ReferencedMessageForwardSources" (Aeson..:? "message")) >>> \case
    Just (Just message) -> messageForwardSources message
    _ -> []

messageForwardSources :: Aeson.Value -> [ForwardedSource]
messageForwardSources = \case
  Aeson.Array segments -> mapMaybe forwardedSegmentSource (toList segments)
  _ -> []

forwardedSegmentSource :: Aeson.Value -> Maybe ForwardedSource
forwardedSegmentSource = \case
  Aeson.Object obj
    | Just (Aeson.String type_) <- KeyMap.lookup "type" obj
    , type_ `elem` ["forward", "node"]
    , Just (Aeson.Object data_) <- KeyMap.lookup "data" obj -> do
        let forwardId = KeyMap.lookup "id" data_ >>= forwardIdText
        case KeyMap.lookup "content" data_ of
          Just content -> Just (ForwardedInline forwardId content)
          Nothing | type_ == "forward" -> ForwardedReference <$> forwardId
          Nothing -> Nothing
  _ -> Nothing

forwardIdText :: Aeson.Value -> Maybe Text
forwardIdText = identifierText

identifierText :: Aeson.Value -> Maybe Text
identifierText = \case
  Aeson.String value -> nonEmptyText (Just value)
  value -> show <$> parseReplyId value

valueString :: Aeson.Value -> Maybe Text
valueString = \case
  Aeson.String value -> Just value
  _ -> Nothing

forwardedMessagesText :: Aeson.Value -> Text
forwardedMessagesText =
  (.text) . forwardedMessagesContent

forwardedMessagesContent :: Aeson.Value -> ForwardedContent
forwardedMessagesContent =
  foldMap flattenNode . forwardedMessageNodes
  where
    flattenNode node =
      node.content <> foldMap flattenSource node.sources
    flattenSource = \case
      ForwardedInline _ content -> wrapForwardedContent (forwardedMessagesContent content)
      ForwardedReference _ -> mempty

wrapForwardedContent :: ForwardedContent -> ForwardedContent
wrapForwardedContent content
  | Text.null content.text = content
  | otherwise = ForwardedContent
      { text = "<cosmobot:forwarded_msg>\n" <> content.text <> "\n</cosmobot:forwarded_msg>"
      , imageUrls = content.imageUrls
      , files = content.files
      }

forwardedMessageNodes :: Aeson.Value -> [ForwardedNode]
forwardedMessageNodes value =
  forwardedNode <$> forwardedMessageValues value

forwardedMessageValues :: Aeson.Value -> [Aeson.Value]
forwardedMessageValues value = case value of
  Aeson.Object obj
    | Just (Aeson.Array messages) <- KeyMap.lookup "messages" obj ->
        toList messages
    | Just (Aeson.Array messages) <- KeyMap.lookup "message" obj ->
        toList messages
    | Just (Aeson.Array messages) <- KeyMap.lookup "content" obj ->
        toList messages
  Aeson.Array messages ->
    toList messages
  _ ->
    [value]

forwardedNode :: Aeson.Value -> ForwardedNode
forwardedNode value =
  ForwardedNode
    { content = renderForwardedNode sender content
    , sources
    }
  where
    payload = fromMaybe value (forwardedNodeContent value)
    sender = forwardedNodeSender value
    sources = messageForwardSources payload
    parsedContent = messageContent payload
    content
      | null sources = withRawFallback parsedContent (forwardedNodeRawMessage value)
      | otherwise = parsedContent

data ForwardedSender = ForwardedSender
  { nickname :: !(Maybe Text)
  , userId :: !(Maybe Text)
  }

forwardedNodeSender :: Aeson.Value -> ForwardedSender
forwardedNodeSender value =
  fromMaybe (ForwardedSender Nothing Nothing) (Aeson.parseMaybe parser value)
  where
    parser = Aeson.withObject "ForwardedMessageSender" \o -> do
      type_ <- o Aeson..:? "type"
      data_ <- o Aeson..:? "data"
      sender <- o Aeson..:? "sender"
      let fields = case (type_ :: Maybe Text, data_ :: Maybe Aeson.Value, sender :: Maybe Aeson.Value) of
            (Just "node", Just (Aeson.Object nodeData), _) -> nodeData
            (_, _, Just (Aeson.Object senderData)) -> senderData
            _ -> o
          nickname =
            nonEmptyText (valueString =<< KeyMap.lookup "nickname" fields)
              <|> nonEmptyText (valueString =<< KeyMap.lookup "name" fields)
              <|> nonEmptyText (valueString =<< KeyMap.lookup "card" fields)
          userId =
            (KeyMap.lookup "user_id" fields <|> KeyMap.lookup "uin" fields)
              >>= identifierText
      pure ForwardedSender{nickname, userId}

renderForwardedNode :: ForwardedSender -> ForwardedContent -> ForwardedContent
renderForwardedNode sender content =
  ForwardedContent
    { text = joinMessageTexts (senderLine <> bodyLines)
    , imageUrls = content.imageUrls
    , files = content.files
    }
  where
    senderLine = case (sender.nickname, sender.userId) of
      (Just nickname, Just userId) -> [nickname <> " (QQ: " <> userId <> "):"]
      (Just nickname, Nothing) -> [nickname <> ":"]
      (Nothing, Just userId) -> ["QQ " <> userId <> ":"]
      (Nothing, Nothing) -> []
    bodyLines =
      [content.text | not (Text.null content.text)]
        <> replicate (length content.imageUrls) "[image]"
        <> ["[file: " <> file.name <> "]" | file <- content.files]

messageContent :: Aeson.Value -> ForwardedContent
messageContent value =
  ForwardedContent
    { text = case value of
        Aeson.Object _ -> Text.strip (segmentText value)
        _ -> fromMaybe "" (messageText value)
    , imageUrls = case value of
        Aeson.Object _ -> maybeToList (imageSegmentUrl value)
        _ -> messageImageUrls value
    , files = case value of
        Aeson.Object _ -> maybeToList (fileSegment value)
        _ -> messageFiles value
    }

withRawFallback :: ForwardedContent -> Maybe Text -> ForwardedContent
withRawFallback content rawMessage
  | Text.null content.text = ForwardedContent
      { text = fromMaybe "" (nonEmptyText rawMessage)
      , imageUrls = content.imageUrls
      , files = content.files
      }
  | otherwise = content

forwardedNodeContent :: Aeson.Value -> Maybe Aeson.Value
forwardedNodeContent =
  join . Aeson.parseMaybe parser
  where
    parser =
      Aeson.withObject "ForwardedMessageNode" $ \o -> do
        type_ <- o Aeson..:? "type"
        data_ <- o Aeson..:? "data"
        content <- o Aeson..:? "content"
        message <- o Aeson..:? "message"
        case (type_ :: Maybe Text, data_ :: Maybe Aeson.Value, content, message) of
          (Just "node", Just (Aeson.Object nodeData), _, _) ->
            pure (KeyMap.lookup "content" nodeData)
          (_, _, Just value, _) ->
            pure (Just value)
          (_, _, _, Just value) ->
            pure (Just value)
          _ ->
            pure Nothing

forwardedNodeRawMessage :: Aeson.Value -> Maybe Text
forwardedNodeRawMessage =
  join . Aeson.parseMaybe (Aeson.withObject "ForwardedMessageNode" (Aeson..:? "raw_message"))

joinMessageTexts :: [Text] -> Text
joinMessageTexts =
  Text.intercalate "\n" . filter (not . Text.null) . map Text.strip

imageSegmentUrl :: Aeson.Value -> Maybe Text
imageSegmentUrl = \case
  Aeson.Object obj
    | Just (Aeson.String "image") <- KeyMap.lookup "type" obj
    , Just (Aeson.Object data_) <- KeyMap.lookup "data" obj ->
        case KeyMap.lookup "url" data_ of
          Just (Aeson.String url) | not (Text.null url) -> Just url
          _ -> Nothing
  _ -> Nothing

segmentText :: Aeson.Value -> Text
segmentText = \case
  Aeson.Object obj
    | Just (Aeson.String "text") <- KeyMap.lookup "type" obj
    , Just (Aeson.Object data_) <- KeyMap.lookup "data" obj
    , Just (Aeson.String text) <- KeyMap.lookup "text" data_ ->
        text
    | Just (Aeson.String "at") <- KeyMap.lookup "type" obj
    , Just (Aeson.Object data_) <- KeyMap.lookup "data" obj
    , Just value <- KeyMap.lookup "qq" data_
    , Just qq <- mentionValueText value ->
        "@" <> qq
    -- QQ 内置表情：转成对应的 emoji 字符，模型能直接读懂情绪。
    | Just (Aeson.String "face") <- KeyMap.lookup "type" obj
    , Just (Aeson.Object data_) <- KeyMap.lookup "data" obj
    , Just (Aeson.Number faceId) <- KeyMap.lookup "id" data_ ->
        qqFaceEmoji (round faceId)
    -- 表情包：带上原始 label（OneBot 的 summary 字段，如「[动画表情]」）。
    | Just (Aeson.String "mface") <- KeyMap.lookup "type" obj
    , Just (Aeson.Object data_) <- KeyMap.lookup "data" obj
    , Just (Aeson.String summary) <- KeyMap.lookup "summary" data_
    , not (Text.null (Text.strip summary)) ->
        summary
    | Just (Aeson.String "mface") <- KeyMap.lookup "type" obj ->
        "[表情包]"
  _ -> ""

rawMessageText :: Text -> Text
rawMessageText text =
  case Text.breakOn "[CQ:at" text of
    (before, "") ->
      before
    (before, rest) ->
      let afterStart = Text.drop (Text.length "[CQ:at") rest
          (segment, afterSegment) = Text.breakOn "]" afterStart
          renderedMention = maybe "" ("@" <>) (rawMentionValue segment)
          next = Text.drop 1 afterSegment
      in before <> renderedMention <> rawMessageText next

mentionIds :: Aeson.Value -> [Text]
mentionIds = \case
  Aeson.Array segments -> mapMaybe mentionSegmentId (toList segments)
  _ -> []

eventMentionIds :: Event -> [Text]
eventMentionIds event =
  case maybe [] mentionIds event.message of
    [] -> maybe [] rawMentionIds event.rawMessage
    ids -> ids

rawMentionIds :: Text -> [Text]
rawMentionIds text =
  case Text.breakOn "[CQ:at" text of
    (_, "") ->
      []
    (_, rest) ->
      let afterStart = Text.drop (Text.length "[CQ:at") rest
          (segment, afterSegment) = Text.breakOn "]" afterStart
          next = Text.drop 1 afterSegment
      in maybeToList (rawMentionId segment) <> rawMentionIds next

rawMentionId :: Text -> Maybe Text
rawMentionId segment = do
  rawMentionValue segment

rawMentionValue :: Text -> Maybe Text
rawMentionValue =
  rawFieldValue "qq"

mentionSegmentId :: Aeson.Value -> Maybe Text
mentionSegmentId = \case
  Aeson.Object obj
    | Just (Aeson.String "at") <- KeyMap.lookup "type" obj
    , Just (Aeson.Object data_) <- KeyMap.lookup "data" obj
    , Just value <- KeyMap.lookup "qq" data_ ->
        mentionValueText value
  _ -> Nothing

mentionValueText :: Aeson.Value -> Maybe Text
mentionValueText = \case
  Aeson.String "all" -> Nothing
  Aeson.String qq -> Just qq
  value -> Text.pack . show <$> parseReplyId value

replySegmentMessageId :: Aeson.Value -> Maybe Integer
replySegmentMessageId = \case
  Aeson.Array segments -> asum (map replySegmentId (toList segments))
  _ -> Nothing

replySegmentId :: Aeson.Value -> Maybe Integer
replySegmentId = \case
  Aeson.Object obj
    | Just (Aeson.String "reply") <- KeyMap.lookup "type" obj
    , Just (Aeson.Object data_) <- KeyMap.lookup "data" obj
    , Just value <- KeyMap.lookup "id" data_ ->
        parseReplyId value
  _ -> Nothing

parseReplyId :: Aeson.Value -> Maybe Integer
parseReplyId value =
  Aeson.parseMaybe Aeson.parseJSON value <|>
    case value of
      Aeson.String text -> readMaybe (toString text)
      _ -> Nothing

-- | Render an OneBot response payload for a log line, trimmed to a sane length.
qqResponseSummary :: Maybe Aeson.Value -> Text
qqResponseSummary = \case
  Nothing -> "no response data"
  Just value -> Text.take 300 (Text.pack (show value))
