{-# LANGUAGE ScopedTypeVariables #-}
{-|
Module      : Bot.Handler.Ask
Description : Ask command and threaded ask handler
Stability   : experimental
-}

module Bot.Handler.Ask
  ( askHandlers
  )
where

import qualified Bot.Agent as Agent
import qualified Bot.Agent.Tool as AgentTool
import qualified Bot.Agent.Tools.Audio as AudioTools
import qualified Bot.Agent.Tools.Model as ModelTools
import qualified Bot.Agent.Failure as Failure
import Bot.Core.Thread
import Bot.Core.Transcript
import qualified Bot.Effect.Chat as Chat
import qualified Bot.Chat.Bridge.FM as FMBridge
import qualified Bot.Effect.Agent as AgentEffect
import qualified Bot.Effect.AgentAudit as AgentAudit
import qualified Bot.Effect.ChatLog as ChatLog
import qualified Bot.Effect.Concurrency as Concurrency
import qualified Bot.Effect.HTTP as HTTP
import qualified Bot.Effect.LLM as LLM
import qualified Bot.Effect.Media as Media
import qualified Bot.Effect.Memory as Memory
import qualified Bot.Effect.Resource as Resource
import qualified Bot.Effect.Scheduler as Scheduler
import qualified Bot.Effect.Skills as Skills
import qualified Bot.Effect.Storage as Storage
import qualified Bot.Effect.Typst as Typst
import Bot.Core.Route
import Bot.Handler.Ask.Config
import Bot.Handler.Ask.AgentRun (askSystemPrompt, isChatComicRequest, runAskAgentThread)
import Bot.Handler.Ask.Coalesce (coalesceKey, enqueueCoalesced, enqueueCoalescedDebounced, mergeWindowMessages)
import qualified Bot.Handler.Humanlike as Humanlike
import Bot.Core.Message
import Bot.Prelude
import Bot.Storage.Thread
import qualified Bot.Trigger as Trigger
import qualified Data.Foldable as Foldable
import qualified Data.Sequence as Seq
import qualified Data.Text as Text
import Effectful.Timeout
import Effectful.Process
import Effectful.FileSystem

type HandlerEffects es =
  ( Chat.Chat :> es
  , AgentEffect.Agent :> es
  , ChatLog.ChatLog :> es
  , AgentAudit.AgentAudit :> es
  , Concurrency.Concurrency :> es
  , HTTP.HTTP :> es
  , LLM.LLM :> es
  , Media.Media :> es
  , Memory.Memory :> es
  , Resource.Resource :> es
  , Concurrent :> es
  , Skills.Skills :> es
  , Scheduler.Scheduler :> es
  , Storage.Storage :> es
  , Typst.Typst :> es
  , KatipE :> es
  , Prim :> es
  , Process :> es
  , FileSystem :> es
  , Fail :> es
  , Timeout :> es
  , IOE :> es
  )

-- | Routes for ask, draw, private, mention, and reply continuation flows.
askHandlers
  :: HandlerEffects es
  => ChatLog.ChatLog :> es
  => Agent.ToolConfig
  -> [AgentTool.Tool (Eff es)]
  -> AskHandlerConfig
  -> ThreadStore
  -> [RouteHandler es]
askHandlers toolCfg tools cfg threads =
  [ deletedMessageRoute threads
  , naturalHaltRoute threads
  , codexQuotaRoute
  , directVoiceRoute cfg
  , directChatComicRoute toolCfg tools cfg threads
  , conversationRoute toolCfg tools cfg threads
  ]

-- An explicitly addressed comic starts without looking up a previous
-- conversation in the synchronous incoming-message router.
directChatComicRoute
  :: HandlerEffects es
  => Agent.ToolConfig
  -> [AgentTool.Tool (Eff es)]
  -> AskHandlerConfig
  -> ThreadStore
  -> RouteHandler es
directChatComicRoute toolCfg tools cfg threads =
  stopOn (matching \message ->
    message.platform == PlatformQQ
      && isAllowedGroup message
      && isChatComicRequest message
      && (message.digest.mentionsBot || calledByName cfg message
        || Text.toCaseFold (fromMaybe "FM" cfg.name) `Text.isPrefixOf` Text.toCaseFold (Text.stripStart message.text))) \message _ ->
    Concurrency.fireWithHandle "ask.qq-comic" \resource -> do
      logInfo "FM direct QQ comic route accepted"
      let input = inputWithAttachments (Text.strip message.text) message.imageUrls message.files
          transcript = startWithIncomingMessage message input
      void (runAskAgentThread toolCfg tools cfg threads resource Nothing message input transcript)

-- Quota lookup remains available when the selected chat model is exhausted.
codexQuotaRoute :: HandlerEffects es => RouteHandler es
codexQuotaRoute =
  stopOn (matching \message ->
    message.platform == PlatformQQ
      && (isAllowedPrivate message || isAllowedGroup message)
      && isSuperuser message
      && message.senderId == Just FMBridge.fmOwnerQQId
      && isCodexQuotaRequest message.text) \message _ ->
    Concurrency.fire "ask.codex-quota" do
      results <- LLM.queryAccountBalance (Just "codex")
      void (Chat.replyTo (FMBridge.fmStandaloneMessage message) (ModelTools.renderBalanceResults results))
  where
    isCodexQuotaRequest raw =
      let request = Text.toCaseFold raw
      in "codex" `Text.isInfixOf` request
           && any (`Text.isInfixOf` request)
                ["额度", "用量", "限额", "配额", "余额", "quota", "还剩多少", "什么时候重置"]

-- Explicit voice requests bypass the general tool loop. Without this guard a
-- model can incorrectly build an MP3 in a sandbox and send it as a file card.
directVoiceRoute
  :: HandlerEffects es
  => AskHandlerConfig
  -> RouteHandler es
directVoiceRoute cfg =
  stopOn (matching \message ->
    (isAllowedPrivate message || (isAllowedGroup message && (message.digest.mentionsBot || calledByName cfg message)))
      && isVoiceRequest message.text) \message _ ->
    Concurrency.fire "ask.direct-voice" do
      let prompt = voicePrompt message.text
      AudioTools.generateAudioForMessage (FMBridge.fmStandaloneMessage message) prompt >>= \case
        Right _ -> pure ()
        Left err -> void (Chat.replyTo (FMBridge.fmStandaloneMessage message) (FMBridge.fmReplyBody [i|语音发送失败：#{err}|]))

isVoiceRequest :: Text -> Bool
isVoiceRequest raw =
  let input = Text.toCaseFold (Text.filter (not . (`elem` [' ', '\t', '\n', '\r', '\x3000'])) raw)
  in any (`Text.isInfixOf` input)
      [ "发一条语音"
      , "发语音"
      , "发个语音"
      , "说句语音"
      , "说段语音"
      , "用语音回答"
      , "语音回答"
      , "语音来听"
      ]

calledByName :: AskHandlerConfig -> IncomingMessage -> Bool
calledByName cfg message =
  maybe False (\name -> case prefixedText name of MessageFilter matches -> isJust (matches message)) cfg.name

voicePrompt :: Text -> Text
voicePrompt raw =
  let cleaned = Text.strip raw
      markers = ["说：", "说:", "内容：", "内容:", "读：", "读:"]
  in fromMaybe cleaned (listToMaybe [Text.strip rest | marker <- markers, Just rest <- [Text.stripPrefix marker cleaned]])

deletedMessageRoute
  :: (Storage.Storage :> es, Concurrency.Concurrency :> es, KatipE :> es, Prim :> es, Concurrent :> es, IOE :> es)
  => ThreadStore
  -> RouteHandler es
deletedMessageRoute threads =
  stopOn (matching ((== IncomingMessageDeleted) . (.eventKind))) \message _ ->
    for_ message.messageId \messageId -> do
      let messageKey = threadMessageKey message messageId
      runId <- lookupActiveThreadRunId threads messageKey
      halted <- haltThread threads Concurrency.cancel messageKey
      when halted $
        logInfo [i|Halted agent run after active thread message deletion: run_id=#{fromMaybe "-" runId} message_id=#{messageIdText messageId} #{incomingMessageLogLine message}|]

data Policy = Policy
  { msg :: !IncomingMessage
  , calledByName :: !Bool
  , triggered :: !Bool
  , hasPrompt :: !Bool
  , hasImages :: !Bool
  , hasFiles :: !Bool
  , replyTarget :: !ReplyTarget
  }

data ReplyTarget
  = NoReply
  | ActiveThread !ThreadMessageKey !Transcript
  | FinishedThread !ThreadMessageKey !Transcript
  | RecentUserThreadReply !ThreadMessageKey !Transcript !Int
  | OtherReply !MessageId

data Action
  = Steer !MessageInput
  | Continue !ThreadMessageKey !Transcript
  | Fresh
  | FreshFromReply !MessageId
  | Ignore

decide :: Policy -> Action
decide policy
  -- Reply to a "steerable message" (which must be owned by the current sender)
  | ActiveThread{} <- policy.replyTarget
  , policy.triggered
  , Just steer <- steeringInput policy =
      Steer steer

  -- Continuing a finished thread
  | FinishedThread parentKey transcript <- policy.replyTarget =
      if policy.triggered then Continue parentKey transcript else Ignore

  -- Continue the current user's recent thread when a fresh prompt omits reply metadata.
  | RecentUserThreadReply parentKey transcript _ <- policy.replyTarget
  , policy.triggered =
      Continue parentKey transcript

  -- In an allowed group chat, get a reply to a non-thread message
  -- and it does not continue, then start a new thread from the replied-to message
  | isAllowedGroup policy.msg
  , OtherReply msgId <- policy.replyTarget
  , policy.msg.kind == ChatGroup
  , policy.triggered =
      FreshFromReply msgId

  -- Similarly, in an allowed private chat, but do not require explicit triggers
  | isAllowedPrivate policy.msg
  , OtherReply msgId <- policy.replyTarget
  , policy.msg.kind == ChatPrivate
  , policy.triggered =
      FreshFromReply msgId

  -- In an allowed private chat, any non-reply messages start a new thread.
  -- 私聊里的纯图片/文件也算有内容：只认文本会让表情包、截图完全没人回。
  | isAllowedPrivate policy.msg
  , Nothing <- policy.msg.replyToMessageId
  , policy.hasPrompt || policy.hasImages || policy.hasFiles
  , policy.triggered =
      Fresh

  -- In an allowed group chat, mentioned or called by name, non-reply.
  -- accepting all kinds of input
  | isAllowedGroup policy.msg
  , NoReply <- policy.replyTarget
  , policy.msg.kind == ChatGroup
  , policy.triggered
  , policy.hasPrompt || policy.hasImages || policy.hasFiles =
      Fresh

  -- Starting from an untracked reply.
  | OtherReply parentId <- policy.replyTarget
  , policy.triggered =
      FreshFromReply parentId

  -- Ignore other cases.
  | otherwise =
      Ignore

conversationRoute
  :: HandlerEffects es
  => Agent.ToolConfig
  -> [AgentTool.Tool (Eff es)]
  -> AskHandlerConfig
  -> ThreadStore
  -> RouteHandler es
conversationRoute toolCfg tools cfg threads =
  Route Nothing (const True) \message -> do
    logInfo [i|FM conversation route entered|]
    policy <- classifyPolicy cfg threads message
    let action = decide policy
    -- 2026-11-26 所有者：合并窗口。短窗口内收到的多条触发消息并成一次提问，
    -- 避免「同一个人补充一句」「几个人同时提要求」被逐条重复回答。
    -- 窗口时长 / 条数上限 / @ 是否绕过 都可以在 [handler.ask] 配置。
    case action of
      Ignore -> pure Skip
      Steer steer -> steerAction policy steer
      _ -> do
        hlLooked <- timeout 300000 (Humanlike.humanlikeScopeState message)
        let isHumanlike = maybe False (.enabled) hlLooked
            bypassMerge =
              if isHumanlike
                then not (null message.files)
                else cfg.mergeSkipMentions && (message.digest.mentionsBot || isJust message.replyToMessageId)
            windowMs =
              if isHumanlike
                then max 1800 cfg.mergeWindowMs
                else max 0 cfg.mergeWindowMs
        if windowMs <= 0 || bypassMerge
          then pure (StopWith (executeAction policy action))
          else do
            let runEnqueue =
                  if isHumanlike
                    then enqueueCoalescedDebounced windowMs 4200
                    else enqueueCoalesced windowMs
            runEnqueue
              (max 1 cfg.mergeMaxMessages)
              (coalesceKey message)
              message
              \batch -> do
                let merged = mergeWindowMessages batch
                -- 合并后的正文已经没有「fm 」前缀了，直接 classifyPolicy 会判定为「没被叫到」，
                -- 于是整批被丢弃（实测：触发 3 次、回答 0 次）。所以用**最后一条原始消息**
                -- 的分类结果（触发语义来自它），只把正文/附件换成合并后的内容。
                case reverse batch of
                  [] -> pure ()
                  lastMessage : _ -> do
                    basePolicy <- classifyPolicy cfg threads lastMessage
                    let mergedPolicy =
                          basePolicy
                            { msg = merged
                            , calledByName = basePolicy.calledByName
                            , triggered = True
                            , hasPrompt = True
                            , hasImages = not (null merged.imageUrls)
                            , hasFiles = not (null merged.files)
                            }
                    case decide mergedPolicy of
                      Ignore -> pure ()
                      Steer _ -> executeAction mergedPolicy Fresh
                      mergedAction -> executeAction mergedPolicy mergedAction
            pure (StopWith (pure ()))
  where
    steerAction policy steer =
      enqueueActiveThreadSteer threads policy.msg steer >>= \case
        True -> pure (StopWith (pure ()))
        False -> do
          refreshed <- classifyPolicy cfg threads policy.msg
          let fallback = refreshed{replyTarget = withoutActive refreshed.replyTarget}
          case decide fallback of
            Ignore -> pure Skip
            Steer steer' -> steerAction fallback steer'
            other -> pure (StopWith (executeAction fallback other))

    executeAction policy = \case
      Ignore -> pure ()
      Steer _ -> pure ()
      Continue parentKey transcript ->
        Concurrency.fireWithHandle "ask.continue" \resource ->
          continueThread toolCfg tools cfg threads resource policy.msg parentKey transcript
      Fresh ->
        Concurrency.fireWithHandle "ask.fresh" \resource ->
          startAskThread "matched fresh ask route" toolCfg tools cfg threads resource policy.msg (Text.strip policy.msg.text)
      FreshFromReply parentId ->
        Concurrency.fireWithHandle "ask.continue" \resource ->
          startThreadFromReply toolCfg tools cfg threads resource policy.msg parentId

classifyPolicy
  :: (Storage.Storage :> es, Prim :> es, Concurrent :> es, IOE :> es, KatipE :> es)
  => AskHandlerConfig
  -> ThreadStore
  -> IncomingMessage
  -> Eff es Policy
classifyPolicy cfg threads msg = do
  let calledByName = maybe False (\name -> case prefixedText name of MessageFilter matches -> isJust (matches msg)) cfg.name
      hasPrompt = not (Text.null (Text.strip msg.text))
      hasImages = not (null msg.imageUrls)
      hasFiles = not (null msg.files)
      logPlatform = show msg.platform :: String
      logChat = show msg.chatId :: String
      logSender = fromMaybe "-" msg.senderId
  customTrigger <- liftIO (Trigger.loadTriggerConfig msg)
  baseReplyTarget <-
    case threadMessageKey msg <$> msg.replyToMessageId of
      Nothing -> pure NoReply
      Just key -> do
        let logReplyId = messageIdText key.messageId
        lookupActiveThreadReply threads msg key >>= \case
          Just (isOwner, transcript)
            | isOwner -> do
                logInfo [i|FM reply lookup: source=active hit=True owner=True platform=#{logPlatform} chat=#{logChat} reply_to=#{logReplyId} sender_id=#{logSender}|]
                pure (ActiveThread key transcript)
            | otherwise -> do
                logInfo [i|FM reply lookup: source=active hit=True owner=False platform=#{logPlatform} chat=#{logChat} reply_to=#{logReplyId} sender_id=#{logSender}|]
                pure (FinishedThread key transcript)
          Nothing ->
            lookupThreadTranscript threads key >>= \case
              Just transcript -> do
                logInfo [i|FM reply lookup: source=sqlite_or_finished hit=True platform=#{logPlatform} chat=#{logChat} reply_to=#{logReplyId} sender_id=#{logSender}|]
                pure (FinishedThread key transcript)
              Nothing -> do
                -- 这里原本记 warning（source=active_and_sqlite hit=False），
                -- 但**那句话名不副实**：实测 374 次查找里 365 次（97.6%）走这支。
                --
                -- 原因是 lookupThreadTranscript 只查 ThreadStore（线程存储）。
                -- 群里绝大多数回复是「回复一条 FM 从没参与过的普通消息」——
                -- 那种消息本来就没有 thread，查不到是**常态**，不是异常。
                --
                -- 而且原话不会丢：OtherReply 会走 startThreadFromReply，
                -- 里面用 fetchReferencedMessage → Chat.getMessageContent
                -- **直接向平台取那条消息**，不依赖这个查询。
                --
                -- 所以降级为 info 并改写：它只说明「这条回复没有对应的线程」，
                -- 而那是正常情况。保留 warning 会让真问题淹没在假警告里。
                logInfo [i|FM reply lookup: no_thread_for_this_reply platform=#{logPlatform} chat=#{logChat} reply_to=#{logReplyId} sender_id=#{logSender}|]
                pure (OtherReply key.messageId)
  let codexGroupRequest = Agent.isGroupCodexRequest msg
      triggered = codexGroupRequest || defaultTrigger
      defaultTrigger = case customTrigger of
          Nothing -> isAllowedPrivate msg || (isAllowedGroup msg && (msg.digest.mentionsBot || calledByName))
          Just config ->
            -- 私聊是一对一会话：对方说话就是冲着 FM 来的，不需要再喊名字。
            -- 原来这里没有私聊这一档，而 triggerMatches 只认 prefix/mention/name/
            -- keyword，于是出现倒挂：没配置的私聊能直接说话，配置过的主人反而
            -- 必须发「fm 」（所有者 2026-10-23 提的）。群聊规则完全不动。
            (isAllowedPrivate msg
              || Trigger.triggerMatches (fromMaybe "FM" cfg.name) config msg
              || isTriggerManagementRequest cfg msg)
              && not (Trigger.triggerConfigHasMode Trigger.TriggerReply config && isOtherReply baseReplyTarget)
  replyTarget <-
    if triggered && not codexGroupRequest && hasPrompt && isNoReply baseReplyTarget
      then lookupRecentUserThread threads msg recentUserThreadWindowSeconds >>= \case
        Just (parentKey, transcript, ageSeconds) -> do
          let recentThreadId = messageIdText parentKey.messageId
          logInfo [i|thread_resume=recent user_id=#{logSender} thread_id=#{recentThreadId} age=#{ageSeconds}|]
          pure (RecentUserThreadReply parentKey transcript ageSeconds)
        Nothing -> pure baseReplyTarget
      else pure baseReplyTarget
  logInfo [i|FM trigger check: platform=#{logPlatform} chat=#{logChat} sender=#{logSender} customTrigger=#{isJust customTrigger} calledByName=#{calledByName} mentionsBot=#{msg.digest.mentionsBot} allowedGroup=#{isAllowedGroup msg} allowedPrivate=#{isAllowedPrivate msg} triggered=#{triggered} hasPrompt=#{hasPrompt}|]

  pure Policy{msg, calledByName, triggered, hasPrompt, hasImages, hasFiles, replyTarget}

recentUserThreadWindowSeconds :: Int
recentUserThreadWindowSeconds = 30 * 60

isNoReply :: ReplyTarget -> Bool
isNoReply NoReply = True
isNoReply _ = False

isOtherReply :: ReplyTarget -> Bool
isOtherReply OtherReply{} = True
isOtherReply _ = False

isTriggerManagementRequest :: AskHandlerConfig -> IncomingMessage -> Bool
isTriggerManagementRequest cfg message =
  (message.digest.senderIsSuperuser || message.digest.mentionsBot || calledByName cfg message)
    && any (`Text.isInfixOf` normalized) managementPhrases
  where
    normalized = Text.toCaseFold (Text.filter (not . (`elem` [' ', '\t', '\n', '\r', '\x3000'])) message.text)
    managementPhrases =
      [ "恢复默认触发"
      , "恢复这个群的默认触发"
      , "恢复这个房间的默认触发"
      , "查看当前房间的触发"
      , "查看当前群的触发"
      , "修改触发方式"
      , "设置触发方式"
      , "增加触发方式"
      , "删除触发方式"
      ]

withoutActive :: ReplyTarget -> ReplyTarget
withoutActive = \case
  ActiveThread key transcript -> FinishedThread key transcript
  target -> target

steeringInput :: Policy -> Maybe MessageInput
steeringInput policy = do
  guard (isJust policy.msg.replyToMessageId && (policy.hasPrompt || policy.hasImages || policy.hasFiles))
  pure $
    inputWithAttachments
      (promptWithCurrentFiles (promptOrImageDefault policy.msg.text policy.msg.imageUrls) policy.msg.files)
      policy.msg.imageUrls
      policy.msg.files

drawRoute
  :: HandlerEffects es
  => ChatLog.ChatLog :> es
  => AskHandlerConfig
  -> ThreadStore
  -> RouteHandler es
drawRoute cfg threads =
  withHelp (RouteHelp (cfg.drawCommand <> " <prompt>") "Generate an image from a prompt.") $
  requireAuth (\message -> isAllowedPrivate message || isAllowedGroup message || (message.kind == ChatGroup && message.digest.mentionsBot)) (\_ -> pure ()) $
    stopOn (command cfg.drawCommand) \message prompt ->
      Concurrency.fire "ask.draw" $
        startDrawThread "matched draw route" cfg threads message prompt

askRoute
  :: HandlerEffects es
  => Agent.ToolConfig
  -> [AgentTool.Tool (Eff es)]
  -> AskHandlerConfig
  -> ThreadStore
  -> RouteHandler es
askRoute toolCfg tools cfg threads =
  withHelp (RouteHelp (cfg.command <> " <prompt>") "Start an agent conversation.") $
  requireAuth (\message -> isAllowedPrivate message || isAllowedGroup message || (message.kind == ChatGroup && message.digest.mentionsBot)) (\_ -> pure ()) $
    stopOn (command cfg.command) \message prompt ->
      Concurrency.fireWithHandle "ask.command" \resource ->
        startAskThread "matched ask route" toolCfg tools cfg threads resource message prompt

naturalHaltRoute
  :: Chat.Chat :> es
  => Storage.Storage :> es
  => Concurrency.Concurrency :> es
  => KatipE :> es
  => Prim :> es
  => Concurrent :> es
  => IOE :> es
  => ThreadStore
  -> RouteHandler es
naturalHaltRoute threads =
  stopOn naturalHaltFilter (handleHalt threads)

naturalHaltFilter :: MessageFilter Text
naturalHaltFilter = MessageFilter \message ->
  if message.digest.mentionsBot && naturalHaltIntent message.text
    then Just (if naturalAllHaltIntent message.text then "all" else "")
    else Nothing

naturalHaltIntent :: Text -> Bool
naturalHaltIntent text =
  let input = Text.toLower (Text.filter (not . (`elem` [' ', '\t', '\n', '\r', '\x3000'])) text)
  in any (`Text.isInfixOf` input)
      [ "停止当前任务", "停止agent", "停止任务", "停掉当前任务", "全部停止" ]

naturalAllHaltIntent :: Text -> Bool
naturalAllHaltIntent text =
  let input = Text.toLower (Text.filter (not . (`elem` [' ', '\t', '\n', '\r', '\x3000'])) text)
  in "全部停止" `Text.isInfixOf` input

handleHalt
  :: (Chat.Chat :> es, Storage.Storage :> es, Concurrency.Concurrency :> es, KatipE :> es, Prim :> es, Concurrent :> es, IOE :> es)
  => ThreadStore
  -> IncomingMessage
  -> Text
  -> Eff es ()
handleHalt threads message args
  | Text.null input, isJust message.replyToMessageId = do
      halted <- haltThreadForMessage threads Concurrency.cancel message
      logHalted halted
  | Text.null input = do
      active <- listActiveThreadsForMessage threads message
      case listToMaybe active of
        Nothing -> void $ Chat.replyTo message "当前没有可停止的任务。"
        Just thread -> do
          halted <- haltActiveThreadsForMessage threads Concurrency.cancel message [thread.id]
          void $ Chat.replyTo message (if null halted then "当前任务已经结束。" else "已停止当前任务。")
  | input == "all", isNothing message.replyToMessageId = do
      if isSuperuser message
        then do
          active <- listActiveThreadsForMessage threads message
          halted <- haltActiveThreadsForMessage threads Concurrency.cancel message (map (.id) active)
          logInfo [i|halted #{length halted} active threads|]
          void $ Chat.replyTo message [i|已停止当前窗口的全部任务（#{length halted} 个）。|]
        else
          void $ Chat.replyTo message "只有 superuser 可以执行全部停止。"
  | otherwise =
      case traverse parseThreadId (Text.words input) of
        Nothing ->
          void $ Chat.replyTo message "Usage: !halt, !halt all, or !halt <id>..."
        Just threadIds -> do
          halted <- haltActiveThreadsForMessage threads Concurrency.cancel message (ordNub threadIds)
          logInfo [i|halted #{length halted} requested active threads|]
  where
    input = Text.strip args
    logHalted True = logInfo "halted"
    logHalted False = logInfo "couldn't halt active thread"

parseThreadId :: Text -> Maybe Concurrency.Id
parseThreadId value = do
  threadId <- readMaybe (toString value)
  guard (threadId > 0)
  pure (Concurrency.Id threadId)

renderActiveThreads :: [ActiveThreadInfo] -> Text
renderActiveThreads [] =
  "No active threads."
renderActiveThreads threads =
  Text.unlines
    [ "- " <> show thread.id.unId <> ": " <> Text.take 20 (Text.unwords (Text.words thread.prompt))
    | thread <- threads
    ]

startAskThread
  :: HandlerEffects es
  => Text
  -> Agent.ToolConfig
  -> [AgentTool.Tool (Eff es)]
  -> AskHandlerConfig
  -> ThreadStore
  -> Concurrency.Handle
  -> IncomingMessage
  -> Text
  -> Eff es ()
startAskThread label toolCfg tools cfg threads resource message prompt = do
  logDebug [i|#{label}: #{show message :: String}|]
  logInfo [i|#{label}: #{incomingMessageLogLine message}|]
  referenced <- fetchReferencedMessage message
  let contextImages = maybe [] (.imageUrls) referenced <> message.imageUrls
  let contextFiles = referencedFiles referenced <> message.files
  let contextPrompt = promptWithCurrentFiles (promptWithReferencedContext prompt referenced contextImages) message.files
  let input = inputWithAttachments contextPrompt contextImages contextFiles
  let transcript = startWithIncomingMessage message input
  void $ runAskAgentThread toolCfg tools cfg threads resource Nothing message input transcript

startDrawThread
  :: HandlerEffects es
  => ChatLog.ChatLog :> es
  => Text
  -> AskHandlerConfig
  -> ThreadStore
  -> IncomingMessage
  -> Text
  -> Eff es ()
startDrawThread label cfg threads message prompt = do
  logDebug [i|#{label}: #{show message :: String}|]
  logInfo [i|#{label}: #{incomingMessageLogLine message}|]
  referenced <- fetchReferencedMessage message
  let contextImages = maybe [] (.imageUrls) referenced <> message.imageUrls
  let contextFiles = referencedFiles referenced <> message.files
  let contextPrompt = promptWithCurrentFiles (promptWithReferencedContext prompt referenced contextImages) message.files
  let input = inputWithAttachments contextPrompt contextImages contextFiles
  let transcript = startWithIncomingMessage message input
  -- 画图路径不是聊天，按非拟人模式拼提示词。
  -- 快捷路径（纯打招呼）不进 agent 运行时，typing 中间件不会装；
  -- 这里手动推一次「正在输入」，否则私聊里这类回复完全没有提示。
  void (trySync (Chat.setTyping message 30000))
  systemPrompt <- askSystemPrompt cfg False message
  answer <- drawTranscript systemPrompt transcript
  responseId <- listToMaybe . rights <$> Chat.replyTo message answer
  -- Carry the id the platform returned, so the recorded row can be found again
  -- when someone quotes it.
  ChatLog.recordSelfMessage message responseId answer
  rememberThreadTranscript threads (threadMessageKey message <$> responseId) (appendAssistant answer transcript)

fetchReferencedMessage
  :: (Chat.Chat :> es, ChatLog.ChatLog :> es, Media.Media :> es, KatipE :> es)
  => IncomingMessage
  -> Eff es (Maybe ReferencedMessage)
fetchReferencedMessage message =
  case message.replyToMessageId of
    Nothing ->
      pure Nothing
    Just messageId ->
      ChatLog.lookupMessage message messageId >>= \case
        Just entry -> do
          let refMsg = chatLogEntryReferencedMessage entry
          if null refMsg.files && needsFileBackfill entry
            then do
              logDebug [i|referenced message missing files in chat log; fetching from platform: message=#{messageIdText messageId}|]
              Chat.getMessageContent message messageId >>= \case
                Just platformRef -> Just <$> Media.normalizeReferencedMessage platformRef
                Nothing -> pure (Just refMsg)
            else do
              logDebug [i|referenced message resolved from chat log: message=#{messageIdText messageId}|]
              pure (Just refMsg)
        Nothing ->
          Chat.getMessageContent message messageId >>= traverse Media.normalizeReferencedMessage

needsFileBackfill :: ChatLog.ChatLogEntry -> Bool
needsFileBackfill entry =
  "[file:" `Text.isInfixOf` entry.text
    || (Text.null (Text.strip entry.text) && null entry.imageUrls)

chatLogEntryReferencedMessage :: ChatLog.ChatLogEntry -> ReferencedMessage
chatLogEntryReferencedMessage entry =
  ReferencedMessage
    { messageId = entry.messageId
    , senderDisplayName = entry.senderUsername
    , senderIdentifier = entry.senderId
    , senderIsBot = entry.isBot
    , text = entry.text
    , imageUrls = entry.imageUrls
    , files = extractLoggedFiles entry.text
    }

extractLoggedFiles :: Text -> [MessageFile]
extractLoggedFiles =
  mapMaybe parseLoggedFileLine . Text.lines
  where
    parseLoggedFileLine line = do
      afterPrefix <- Text.stripPrefix "[file: " (Text.strip line)
      body <- Text.stripSuffix ")]" afterPrefix
      let (namePart, refWithSep) = Text.breakOnEnd " (" body
      guard (not (Text.null namePart))
      let name = Text.strip (Text.dropEnd 2 namePart)
          ref = Text.strip refWithSep
      guard (not (Text.null name) && not (Text.null ref))
      pure MessageFile{name, ref}

startThreadFromReply
  :: HandlerEffects es
  => Agent.ToolConfig
  -> [AgentTool.Tool (Eff es)]
  -> AskHandlerConfig
  -> ThreadStore
  -> Concurrency.Handle
  -> IncomingMessage
  -> MessageId
  -> Eff es ()
startThreadFromReply toolCfg tools cfg threads resource message parentId = do
  logDebug [i|starting thread from mentioned reply: #{show message :: String}|]
  logInfo [i|starting thread from mentioned reply: #{incomingMessageLogLine message}|]
  referenced <- fetchReferencedMessage message{replyToMessageId = Just parentId}
  let contextImages = maybe [] (.imageUrls) referenced <> message.imageUrls
  let contextFiles = referencedFiles referenced <> message.files
  let prompt = promptWithCurrentFiles (promptWithReferencedContext message.text referenced contextImages) message.files
  unless (Text.null prompt && null contextImages) do
    let input = inputWithAttachments prompt contextImages contextFiles
    let transcript = startWithIncomingMessage message input
    void $ runAskAgentThread toolCfg tools cfg threads resource (Just (threadMessageKey message parentId)) message input transcript

continueThread
  :: HandlerEffects es
  => Agent.ToolConfig
  -> [AgentTool.Tool (Eff es)]
  -> AskHandlerConfig
  -> ThreadStore
  -> Concurrency.Handle
  -> IncomingMessage
  -> ThreadMessageKey
  -> Transcript
  -> Eff es ()
continueThread toolCfg tools cfg threads resource message parentKey transcript = do
  logDebug [i|continuing thread: #{show message :: String}|]
  logInfo [i|continuing thread: #{incomingMessageLogLine message}|]
  let prompt = promptWithCurrentFiles (promptOrImageDefault message.text message.imageUrls) message.files
  let input = inputWithAttachments prompt message.imageUrls message.files
  let nextTranscript =
        appendIncomingMessage message input (withoutLegacySystemPrompt transcript)
  void $ runAskAgentThread toolCfg tools cfg threads resource (Just parentKey) message input nextTranscript

withoutLegacySystemPrompt :: Transcript -> Transcript
withoutLegacySystemPrompt transcript@(Transcript messages) =
  case Seq.viewl messages of
    message Seq.:< rest
      | message.role == "system"
      , not (isCompactionSummary message) ->
          Transcript rest
    _ ->
      transcript

isCompactionSummary :: LLM.ChatMessage -> Bool
isCompactionSummary message =
  case message.content of
    Just (LLM.TextContent content) ->
      "The earlier transcript was compacted." `Text.isPrefixOf` content
    _ ->
      False

drawTranscript
  :: (LLM.LLM :> es, KatipE :> es)
  => Text
  -> Transcript
  -> Eff es Text
drawTranscript systemPrompt transcript =
  LLM.askImageWithHistory (LLM.systemText systemPrompt : Foldable.toList transcript.messages) `catchSync` \err -> do
    logError [i|LLM image request failed: #{show err :: String}|]
    pure ("Image generation failed: " <> (Failure.failureFromException err).userMessage)


promptOrImageDefault :: Text -> [Text] -> Text
promptOrImageDefault prompt imageUrls
  | not (Text.null stripped) = stripped
  | null imageUrls = ""
  | otherwise = "请根据图片回答。"
  where
    stripped = Text.strip prompt

promptWithReferencedContext :: Text -> Maybe ReferencedMessage -> [Text] -> Text
promptWithReferencedContext prompt referenced imageUrls =
  case (promptOrImageDefault prompt imageUrls, referenced >>= referencedMessageContext) of
    ("", Just quotedContext) ->
      [i|请根据被回复消息回答。

被回复消息：
#{quotedContext}|]
    (userPrompt, Just quotedContext) ->
      [i|#{userPrompt}

被回复消息：
#{quotedContext}|]
    (userPrompt, _) ->
      userPrompt

referencedMessageContext :: ReferencedMessage -> Maybe Text
referencedMessageContext referenced =
  if null contextLines
    then Nothing
    else Just (Text.unlines contextLines)
  where
    contextLines =
      referencedSenderLine referenced <> referencedTextLines referenced <> referencedImageLines referenced <> referencedFileLines referenced

referencedSenderLine :: ReferencedMessage -> [Text]
referencedSenderLine referenced =
  [ "被回复用户：" <> Text.intercalate " " (catMaybes [referenced.senderDisplayName, parenthesized <$> referenced.senderIdentifier])
  | isJust referenced.senderDisplayName || isJust referenced.senderIdentifier
  ]
  where
    parenthesized value =
      "(" <> value <> ")"

referencedTextLines :: ReferencedMessage -> [Text]
referencedTextLines referenced =
  [ text | let text = Text.strip referenced.text, not (Text.null text) ]

referencedImageLines :: ReferencedMessage -> [Text]
referencedImageLines referenced =
  [ "被回复图片：" <> Text.intercalate ", " imageUrls
  | let imageUrls = filter (not . Text.null) (map Text.strip referenced.imageUrls)
  , not (null imageUrls)
  ]

fileUsageHintLine :: [MessageFile] -> [Text]
fileUsageHintLine files
  | null files = []
  | otherwise =
      ["（附件已缓存：小文本可用 media_text(media_id) 读取；大文件或需跑代码/重排计算请直接用 sandbox(op=\"create\") + media_to_file(media_id, path) 导入沙箱执行 Python）"]

referencedFileLines :: ReferencedMessage -> [Text]
referencedFileLines referenced =
  [ "被回复文件：" <> renderMessageFile file
  | file <- uniqueFiles
  ] <> fileUsageHintLine uniqueFiles
  where
    uniqueFiles = ordNubOn (.ref) referenced.files

referencedFiles :: Maybe ReferencedMessage -> [MessageFile]
referencedFiles =
  maybe [] (ordNubOn (.ref) . (.files))

promptWithCurrentFiles :: Text -> [MessageFile] -> Text
promptWithCurrentFiles prompt files =
  Text.intercalate "\n" $
    filter (not . Text.null)
      [ Text.strip prompt
      , Text.unlines (["附件：" <> renderMessageFile file | file <- uniqueFiles] <> fileUsageHintLine uniqueFiles)
      ]
  where
    uniqueFiles = ordNubOn (.ref) files

renderMessageFile :: MessageFile -> Text
renderMessageFile file =
  file.name <> " (" <> file.ref <> ")"
