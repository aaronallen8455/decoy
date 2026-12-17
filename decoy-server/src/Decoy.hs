{-# LANGUAGE OverloadedStrings #-}
module Decoy
  ( -- * Starting a server instance
    withDecoyServer
  , runDecoyServer
  , decoyServerAsync
  , runDecoyServerFromCmdLine
    -- * Modify a running instance
  , addRules
  , removeRules
  , withRules
  , addModifiers
  , removeModifiers
  , withModifiers
  , reset
    -- * Captured requests
  , getCapturedRequests
  , getCapturedRequestsByKey
  , clearCapturedRequests
  , clearAllCapturedRequests
    -- * Types
  , DecoyCtx(..)
  , LoggingOpt(..)
  , R.Router
  , module Rule
  , module Mod
  , module CR
  ) where

import           Control.Concurrent (threadDelay)
import qualified Control.Concurrent.Async as Async
import           Control.Concurrent.MVar
import           Control.Concurrent.STM
import           Control.DeepSeq (($!!))
import           Control.Exception (bracket, throwIO)
import           Control.Monad (foldM, unless, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Diff as AD
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as BS8
import qualified Data.CaseInsensitive as CI
import           Data.Foldable
import qualified Data.IntSet as IS
import qualified Data.List as List
import qualified Data.JSONPath as JP
import qualified Data.Map.Strict as M
import           Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as T
import           Data.Traversable (for)
import qualified Network.HTTP.Types as Http
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import qualified Options.Applicative as OP
import           Options.Applicative.Help.Pretty ((.$.), Doc)
import qualified System.Directory as Dir
import qualified System.Log.FastLogger as Log
import qualified System.Log.FastLogger.Date as Date
import qualified Text.Mustache as Stache

import           Decoy.CapturedRequest as CR
import           Decoy.Modifier as Mod
import qualified Decoy.Router as R
import           Decoy.Rule as Rule

-- | Holds the state related to a decoy server instance.
--
-- @since 0.1.0.0
data DecoyCtx = DC
  { dcRouter :: TVar R.Router
  , dcRuleIds :: TVar (M.Map Rule.RuleId [Rule.PathPart])
  , dcNextRuleId :: TVar Rule.RuleId
    -- ^ IDs are never reused, even after a reset
  , dcFileCache :: MVar FileCache
  , dcModifiers :: TVar (M.Map ModifierId ModifierWithId)
  , dcNextModifierId :: TVar ModifierId
  , dcRulesFiles :: [FilePath]
  , dcCapturedRequests :: TVar (M.Map T.Text CapturedRequests)
  }

-- | Requests captured for a single endpoint identifier.
data CapturedRequests = MkCapturedRequests
  { crsAll :: Seq.Seq CapturedRequest
  , crsByKey :: M.Map T.Text IS.IntSet
    -- ^ Indexes into 'crsAll'. Ascending order matches insertion order.
  }

emptyCapturedRequests :: CapturedRequests
emptyCapturedRequests = MkCapturedRequests Seq.empty M.empty

addCapturedRequest :: [T.Text] -> CapturedRequest -> CapturedRequests -> CapturedRequests
addCapturedRequest keys captured crs =
  MkCapturedRequests
    { crsAll = crsAll crs Seq.|> captured
    , crsByKey = foldl' (\m k -> M.insertWith IS.union k (IS.singleton idx) m)
                        (crsByKey crs)
                        keys
    }
  where
    idx = Seq.length (crsAll crs)

data Config = MkConfig
  { stdoutLogger :: Maybe Log.TimedFastLogger
  , stderrLogger :: Maybe Log.TimedFastLogger
  , quiet :: Bool
  , verbose :: Bool
  , port :: Warp.Port
  }

withConfig :: Warp.Port -> LoggingOpt -> (Config -> IO a) -> IO a
withConfig port logOpt cont =
  case logOpt of
    NoLogging -> cont MkConfig
      { stdoutLogger = Nothing
      , stderrLogger = Nothing
      , quiet = True
      , verbose = False
      , port = port
      }
    Logging -> do
      timeCache <- Date.newTimeCache Date.simpleTimeFormat
      Log.withTimedFastLogger timeCache (Log.LogStdout Log.defaultBufSize) $ \stdoutLogger ->
        Log.withTimedFastLogger timeCache (Log.LogStderr Log.defaultBufSize) $ \stderrLogger ->
          cont MkConfig
            { stdoutLogger = Just stdoutLogger
            , stderrLogger = Just stderrLogger
            , quiet = False
            , verbose = False
            , port = port
            }
    VerboseLogging -> do
      timeCache <- Date.newTimeCache Date.simpleTimeFormat
      Log.withTimedFastLogger timeCache (Log.LogStdout Log.defaultBufSize) $ \stdoutLogger ->
        Log.withTimedFastLogger timeCache (Log.LogStderr Log.defaultBufSize) $ \stderrLogger ->
          cont MkConfig
            { stdoutLogger = Just stdoutLogger
            , stderrLogger = Just stderrLogger
            , quiet = False
            , verbose = True
            , port = port
            }

type FileCache = M.Map FilePath Stache.Template

-- | Indicates what mode of logging to use
--
-- @since 0.1.0.0
data LoggingOpt
  = NoLogging -- ^ Suppress all logging
  | Logging -- ^ Print default logging messages to stdout and stderr
  | VerboseLogging -- ^ Print verbose logging messages to stdout and stderr

-- | Run a decoy server in a child thread given a port and optional rules files.
--
-- __Example:__
--
-- @
-- withDecoyServer 8080 [] NoLogging $ \dc -> do
--    addRules dc someRules
--    _ <- httpBS "GET http://localhost:8080/some/path"
-- @
--
-- @since 0.1.0.0
withDecoyServer
  :: Warp.Port
  -> [FilePath]
  -> LoggingOpt
  -> (DecoyCtx -> IO a)
  -> IO a
withDecoyServer port rulesFiles loggingOpt cont = do
  dc <- initDecoyCtx rulesFiles
  ready <- newEmptyMVar
  Async.withAsync (runServer port loggingOpt dc ready) $ \server -> do
    waitForServer ready server
    cont dc

-- | Run a decoy server in the returned @Async@. The caller is responsible for
-- canceling the async. Returns once the server is accepting connections.
--
-- @since 0.1.0.0
decoyServerAsync
  :: Warp.Port
  -> [FilePath]
  -> LoggingOpt
  -> IO (DecoyCtx, Async.Async ())
decoyServerAsync port rulesFiles loggingOpt = do
  dc <- initDecoyCtx rulesFiles
  ready <- newEmptyMVar
  server <- Async.async $ runServer port loggingOpt dc ready
  waitForServer ready server
  pure (dc, server)

-- | Runs the server, filling the given @MVar@ once it is accepting connections.
runServer :: Warp.Port -> LoggingOpt -> DecoyCtx -> MVar () -> IO ()
runServer port loggingOpt dc ready =
  withConfig port loggingOpt $ \cfg ->
    Warp.runSettings settings $ app cfg dc
  where
    settings = Warp.setPort port
             . Warp.setBeforeMainLoop (void $ tryPutMVar ready ())
             $ Warp.defaultSettings

-- | Waits until the server is accepting connections, rethrowing any exception
-- that occurred during startup, such as the port being unavailable.
waitForServer :: MVar () -> Async.Async () -> IO ()
waitForServer ready server = do
  result <- Async.race (readMVar ready) (Async.waitCatch server)
  case result of
    Left () -> pure ()
    Right (Left err) -> throwIO err
    Right (Right ()) -> fail "Decoy server exited during startup"

-- | Run a decoy server synchronously given a port and optional rules files.
--
-- @since 0.1.0.0
runDecoyServer :: Warp.Port -> [FilePath] -> LoggingOpt -> IO ()
runDecoyServer port rulesFiles loggingOpt = do
  dc <- initDecoyCtx rulesFiles
  withConfig port loggingOpt $ \cfg ->
    Warp.run port $ app cfg dc

-- | Initializes the server from command line arguments.
--
-- @since 0.1.0.0
runDecoyServerFromCmdLine :: IO ()
runDecoyServerFromCmdLine = do
  timeCache <- Date.newTimeCache Date.simpleTimeFormat
  Log.withTimedFastLogger timeCache (Log.LogStdout Log.defaultBufSize) $ \stdoutLogger ->
    Log.withTimedFastLogger timeCache (Log.LogStderr Log.defaultBufSize) $ \stderrLogger -> do
      let configParser =
            MkConfig
              (Just stdoutLogger)
              (Just stderrLogger)
              <$> OP.switch
                  ( OP.long "quiet"
                 <> OP.short 'q'
                 <> OP.help "Suppress all logging"
                  )
              <*> OP.switch
                  ( OP.long "verbose"
                 <> OP.short 'v'
                 <> OP.help "Log all requests and responses"
                  )
              <*> OP.option OP.auto
                  ( OP.long "port"
                 <> OP.short 'p'
                 <> OP.help "Network port the server will bind to"
                 <> OP.showDefault
                 <> OP.value 9000
                 <> OP.metavar "PORT"
                  )
          rulesFilesParser = OP.many $
            OP.option OP.str
              ( OP.long "rules-file"
             <> OP.short 'f'
             <> OP.help "Path to a file containing rules to load on startup. Can be used multiple times for multiple files."
             <> OP.metavar "FILE"
              )
          opts = OP.info (OP.helper <*> ((,) <$> configParser <*> rulesFilesParser))
            ( OP.fullDesc
            <> OP.progDesc "Highly customizable mock data server"
            <> OP.headerDoc (Just logo)
            )
      (cfg, rulesFiles) <- OP.execParser opts
      dc <- initDecoyCtx rulesFiles
      logInfo cfg $ "Decoy starting on port " <> Log.toLogStr (show (port cfg))
      Warp.run (port cfg) $ app cfg dc

logo :: Doc
logo = " decoy      .-."
   .$. "    ,      ( {o\\"
   .$. "    {`\"=,___) (`~"
   .$. "     \\  ,_.-   )"
   .$. "~^~^~^`- ~^ ~^ '~^~^~^~"

initDecoyCtx :: [FilePath] -> IO DecoyCtx
initDecoyCtx rulesFiles = do
  rules <- loadRulesFiles rulesFiles
  initRouter <- newTVarIO R.emptyRouter
  initFileCache <- newMVar mempty
  initRuleIds <- newTVarIO mempty
  initNextRuleId <- newTVarIO initRuleId
  initModifiers <- newTVarIO mempty
  initNextModifierId <- newTVarIO initModifierId
  initCapturedRequests <- newTVarIO mempty
  let dc = DC
        { dcRouter = initRouter
        , dcRuleIds = initRuleIds
        , dcNextRuleId = initNextRuleId
        , dcNextModifierId = initNextModifierId
        , dcRulesFiles = rulesFiles
        , dcFileCache = initFileCache
        , dcModifiers = initModifiers
        , dcCapturedRequests = initCapturedRequests
        }
  void $ addRules dc rules
  pure dc

-- | Add new rules to running decoy server.
--
-- @since 0.1.0.0
addRules :: DecoyCtx -> [Rule] -> IO [RuleWithId]
addRules dc = atomically . addRulesSTM dc

addRulesSTM :: DecoyCtx -> [Rule] -> STM [RuleWithId]
addRulesSTM dc ruleSpecs = do
  nextId <- readTVar (dcNextRuleId dc)
  let rules = zipWith (\i r -> (i, r { ruleId = i })) [nextId ..] ruleSpecs
      pathsWithIds = fmap (fmap (reqPath . request)) rules
  writeTVar (dcNextRuleId dc) $! iterate succ nextId !! length rules
  modifyTVar' (dcRuleIds dc) (<> M.fromList pathsWithIds)
  modifyTVar' (dcRouter dc) $ R.addRouterRules (snd <$> rules)
  pure $ snd <$> rules

-- | Remove a rule from a decoy server.
removeRuleSTM :: DecoyCtx -> RuleId -> STM ()
removeRuleSTM dc rId = do
  rIds <- readTVar $ dcRuleIds dc
  for_ (M.lookup rId rIds) $ \path ->
    modifyTVar' (dcRouter dc) $ R.removeRouterRule rId path
  writeTVar (dcRuleIds dc) $! M.delete rId rIds

-- | Remove given rules from a decoy server.
--
-- @since 0.1.0.0
removeRules :: DecoyCtx -> [RuleId] -> IO ()
removeRules dc = atomically . traverse_ (removeRuleSTM dc)

-- | Run an action with the given rules added and remove them afterwards
--
-- @since 0.1.0.0
withRules :: DecoyCtx -> [Rule] -> IO a -> IO a
withRules dc rules action =
  bracket
    (map ruleId <$> addRules dc rules)
    (removeRules dc)
    (const action)

-- | Add new modifiers to running decoy server.
--
-- @since 0.1.0.0
addModifiers :: DecoyCtx -> [Modifier] -> IO [ModifierWithId]
addModifiers dc modifiers = atomically $ do
  nextModId <- readTVar (dcNextModifierId dc)
  let newModifiers =
        zipWith (\i m -> (i, m { modifierId = i })) [nextModId ..] modifiers
  writeTVar (dcNextModifierId dc) $! iterate succ nextModId !! length modifiers
  modifyTVar' (dcModifiers dc) (<> M.fromList newModifiers)
  pure $ snd <$> newModifiers

-- | Remove given modifiers from a decoy server.
--
-- @since 0.1.0.0
removeModifiers :: DecoyCtx -> [ModifierId] -> IO ()
removeModifiers dc modIds =
  atomically . modifyTVar' (dcModifiers dc) $ \mods ->
    foldl' (flip M.delete) mods modIds

-- | Run an action with the given modifiers added and remove them afterwards
--
-- @since 0.1.0.0
withModifiers :: DecoyCtx -> [Modifier] -> IO a -> IO a
withModifiers dc rules action =
  bracket
    (map modifierId <$> addModifiers dc rules)
    (removeModifiers dc)
    (const action)

-- | Resets a running server to its initial state. The reset is atomic:
-- concurrent requests observe either the state before or after the reset.
-- If the rules files fail to load, the server state is left unchanged.
-- Cached template files are reloaded. Rule and modifier IDs are not reused
-- after a reset.
--
-- @since 0.1.0.0
reset :: DecoyCtx -> IO ()
reset dc = do
  rules <- loadRulesFiles (dcRulesFiles dc)
  atomically $ do
    writeTVar (dcRuleIds dc) mempty
    writeTVar (dcModifiers dc) mempty
    writeTVar (dcRouter dc) R.emptyRouter
    writeTVar (dcCapturedRequests dc) mempty
    void $ addRulesSTM dc rules
  modifyMVar_ (dcFileCache dc) . const $ pure mempty

-- | Get all captured requests for the given endpoint identifier, in the order
-- they were received.
--
-- @since 0.1.0.0
getCapturedRequests :: DecoyCtx -> T.Text -> IO [CapturedRequest]
getCapturedRequests dc ident =
  maybe [] (toList . crsAll) . M.lookup ident <$> readTVarIO (dcCapturedRequests dc)

-- | Get the captured requests for the given endpoint identifier whose value
-- at the configured 'pathToKey' matches the given key, in the order they were
-- received.
--
-- @since 0.1.0.0
getCapturedRequestsByKey :: DecoyCtx -> T.Text -> T.Text -> IO [CapturedRequest]
getCapturedRequestsByKey dc ident key = do
  captured <- readTVarIO (dcCapturedRequests dc)
  pure $ fold $ do
    crs <- M.lookup ident captured
    idxs <- M.lookup key (crsByKey crs)
    pure $ mapMaybe (`Seq.lookup` crsAll crs) (IS.toAscList idxs)

-- | Discard all captured requests for the given endpoint identifier.
--
-- @since 0.1.0.0
clearCapturedRequests :: DecoyCtx -> T.Text -> IO ()
clearCapturedRequests dc ident =
  atomically . modifyTVar' (dcCapturedRequests dc) $ M.delete ident

-- | Discard all captured requests for every endpoint identifier.
--
-- @since 0.1.0.0
clearAllCapturedRequests :: DecoyCtx -> IO ()
clearAllCapturedRequests dc = atomically $ writeTVar (dcCapturedRequests dc) mempty

captureRequestSTM
  :: DecoyCtx
  -> CaptureRequest [JP.JSONPathElement]
  -> CapturedRequest
  -> STM ()
captureRequestSTM dc capture capturedLazy = do
  -- Fully evaluate so that captures don't retain the original request
  captured <- pure $!! capturedLazy
  let keys = case pathToKey capture of
        Nothing -> []
        Just path -> valueToKey <$> JP.executeJSONPath path (Aeson.toJSON captured)
  modifyTVar' (dcCapturedRequests dc) $
    M.alter
      (Just . addCapturedRequest keys captured . fromMaybe emptyCapturedRequests)
      (endpointIdentifier capture)
  where
    valueToKey (Aeson.String t) = t
    valueToKey other = TE.decodeUtf8Lenient . LBS.toStrict $ Aeson.encode other

mkCapturedRequest
  :: Wai.Request
  -> R.QueryParams
  -> LBS.ByteString
  -> Maybe Aeson.Value
  -> M.Map T.Text T.Text
  -> CapturedRequest
mkCapturedRequest req queryMap rawBody mReqJson pathParams =
  MkCapturedRequest
    { crMethod = TE.decodeUtf8Lenient $ Wai.requestMethod req
    , crPath = TE.decodeUtf8Lenient $ Wai.rawPathInfo req
    , crPathParams = pathParams
    , crQuery = queryMap
    , crHeaders = M.fromListWith (\new old -> old <> ", " <> new)
        [ (TE.decodeUtf8Lenient $ CI.foldedCase name, TE.decodeUtf8Lenient val)
        | (name, val) <- Wai.requestHeaders req
        ]
    , crBody = case mReqJson of
        Just json -> json
        Nothing
          | LBS.null rawBody -> Aeson.Null
          | otherwise -> Aeson.String . TE.decodeUtf8Lenient $ LBS.toStrict rawBody
    }

loadRulesFiles :: [FilePath] -> IO [Rule]
loadRulesFiles rulesFiles =
  fmap concat . for rulesFiles $ \rulesFile -> do
    rulesFileExists <- Dir.doesPathExist rulesFile
    if rulesFileExists
       then do
         values <- Aeson.eitherDecodeFileStrict rulesFile
         case traverse compileRule =<< values of
           Left err -> fail $ "Failed to parse rules file: " <> rulesFile <> ": " <> err
           Right rules -> pure rules
       else fail $ "File does not exist: " <> rulesFile

app :: Config -> DecoyCtx -> Wai.Application
app cfg dc req respHandler = do
  let removeTrailingEmpty = reverse . dropEmpty . reverse where
        dropEmpty ("" : rest) = rest
        dropEmpty x = x
      reqPath = removeTrailingEmpty $ Wai.pathInfo req
      queryAll = M.fromListWith (flip (<>))
        [ (TE.decodeUtf8Lenient k, [TE.decodeUtf8Lenient <$> v])
        | (k, v) <- Wai.queryString req
        ]
      queryMap = M.mapMaybe listToMaybe queryAll
      reqHeaders = Wai.requestHeaders req
      reqMethod = Wai.requestMethod req
  reqBodyBS <- Wai.strictRequestBody req
  let eReqBodyJson =
        case lookup Http.hContentType reqHeaders of
          Just ct | "json" `BS.isInfixOf` ct && not (BS8.null reqBodyBS) ->
            Just <$> Aeson.eitherDecode reqBodyBS
          _ -> Right Nothing

  case reqPath of
    ["_add-rules"] ->
      case traverse compileRule
             =<< Aeson.parseEither Aeson.parseJSON
             =<< maybe (Left "No body") Right
             =<< eReqBodyJson of
        Left err -> do
          logVerboseErr cfg $ "_add-rules: Failed to parse request body: " <> Log.toLogStr err
          respHandler
            . Wai.responseLBS Http.badRequest400 []
            $ "Invalid JSON: " <> BS8.pack err
        Right rules -> do
          newRules <- addRules dc rules
          logVerboseInfo cfg $ "Added rules: " <> Log.toLogStr (show newRules)
          respHandler $ jsonResponse (ruleId <$> newRules)

    ["_remove-rules"] ->
      case Aeson.parseEither parseIds
             =<< maybe (Left "No body") Right
             =<< eReqBodyJson of
        Left err -> do
          logVerboseErr cfg $ "_remove-rules: Failed to parse request body: " <> Log.toLogStr err
          respHandler
            . Wai.responseLBS Http.badRequest400 []
            $ "Invalid JSON: " <> BS8.pack err
        Right rIds -> do
          removeRules dc rIds
          logVerboseInfo cfg $ "Removed rules: "
                            <> Log.toLogStr (List.intercalate ", " (show <$> rIds))
          respHandler $ Wai.responseLBS Http.ok200 [] "Rules removed"

    ["_add-modifiers"] ->
      case traverse compileModifier
             =<< Aeson.parseEither Aeson.parseJSON
             =<< maybe (Left "No body") Right
             =<< eReqBodyJson of
        Left err -> do
          logVerboseErr cfg $ "_add-modifiers: Failed to parse request body: " <> Log.toLogStr err
          respHandler
            . Wai.responseLBS Http.badRequest400 []
            $ "Invalid JSON: " <> BS8.pack err
        Right modifiers -> do
          newMods <- addModifiers dc modifiers
          logVerboseInfo cfg $ "Added modifiers: " <> Log.toLogStr (show newMods)
          respHandler $ jsonResponse (modifierId <$> newMods)

    ["_remove-modifiers"] ->
      case Aeson.parseEither parseIds
             =<< maybe (Left "No body") Right
             =<< eReqBodyJson of
        Left err -> do
          logVerboseErr cfg $ "_remove-modifiers: Failed to parse request body: " <> Log.toLogStr err
          respHandler
            . Wai.responseLBS Http.badRequest400 []
            $ "Invalid JSON: " <> BS8.pack err
        Right modIds -> do
          removeModifiers dc modIds
          logVerboseInfo cfg $ "Removed modifiers: "
                            <> Log.toLogStr (List.intercalate ", " (show <$> modIds))
          respHandler $ Wai.responseLBS Http.ok200 [] "Modifiers removed"

    ["_reset"] -> do
      reset dc
      logVerboseInfo cfg "Server reset"
      respHandler $ Wai.responseLBS Http.ok200 [] "server reset"

    ["_captured-requests", ident] ->
      respHandler . jsonResponse =<< getCapturedRequests dc ident

    ["_captured-requests", ident, key] ->
      respHandler . jsonResponse =<< getCapturedRequestsByKey dc ident key

    ["_clear-captured-requests"] -> do
      clearAllCapturedRequests dc
      logVerboseInfo cfg "Cleared all captured requests"
      respHandler $ Wai.responseLBS Http.ok200 [] "Captured requests cleared"

    ["_clear-captured-requests", ident] -> do
      clearCapturedRequests dc ident
      logVerboseInfo cfg $ "Cleared captured requests: " <> Log.toLogStr ident
      respHandler $ Wai.responseLBS Http.ok200 [] "Captured requests cleared"

    _ -> do
      -- Requests to user routes aren't rejected if their body isn't valid
      -- JSON. The body is treated as non-JSON instead.
      mReqJson <- case eReqBodyJson of
        Left err -> do
          logVerboseErr cfg $ "Request body is not valid JSON: " <> Log.toLogStr err
          pure Nothing
        Right mJson -> pure mJson
      let reqInfo = R.MkRequestInfo
            { R.riQuery = queryMap
            , R.riQueryAll = queryAll
            , R.riRawBody = reqBodyBS
            , R.riJsonBody = mReqJson
            , R.riHeaders = reqHeaders
            , R.riMethod = reqMethod
            }
      -- Match rules and modifiers and capture the request in a single
      -- transaction so that the request observes a consistent server state.
      mMatched <- atomically $ do
        router <- readTVar $ dcRouter dc
        for (R.matchEndpoint reqInfo router reqPath) $ \matched -> do
          modifiers <- readTVar (dcModifiers dc)
          let matchedModifiers =
                filter
                  (matchModifier (R.matchedRuleId matched) reqInfo reqPath)
                  (M.elems modifiers)
              ruleCapture =
                [ (capture, R.pathParams matched)
                | Just capture <- [R.captureRequest matched]
                ]
          for_ (ruleCapture <> modifierCaptures reqPath matchedModifiers) $
            \(capture, pathParams) ->
              captureRequestSTM dc capture $
                mkCapturedRequest req queryMap reqBodyBS mReqJson pathParams
          pure (matched, matchedModifiers)
      respHandler =<<
        case mMatched of
          Nothing -> do
            logErr cfg $ "No rule matched: " <>
              if verbose cfg
                 then Log.toLogStr (show req)
                 else Log.toLogStr (Wai.rawPathInfo req)
            pure $ Wai.responseLBS Http.notFound404 [] "No rule matched"
          Just (matched, matchedModifiers) -> do
            let logEndpoint =
                  logMatchedEndpoint cfg reqMethod (Wai.rawPathInfo req <> Wai.rawQueryString req) (R.statusCode matched)
            handleMatchedEndpoint
              cfg
              logEndpoint
              queryMap
              mReqJson
              (dcFileCache dc)
              matched
              matchedModifiers

-- | Parses either a single ID or an array of IDs.
parseIds :: Aeson.FromJSON a => Aeson.Value -> Aeson.Parser [a]
parseIds v@Aeson.Array{} = Aeson.parseJSON v
parseIds v = pure <$> Aeson.parseJSON v

logInfo :: Config -> Log.LogStr -> IO ()
logInfo cfg msg =
  unless (quiet cfg)
    $ traverse_ (applyLogger msg) (stdoutLogger cfg)

logVerboseInfo :: Config -> Log.LogStr -> IO ()
logVerboseInfo cfg msg =
  when (not (quiet cfg) && verbose cfg)
    $ traverse_ (applyLogger msg) (stdoutLogger cfg)

logErr :: Config -> Log.LogStr -> IO ()
logErr cfg msg =
  unless (quiet cfg)
    $ traverse_ (applyLogger msg) (stderrLogger cfg)

logVerboseErr :: Config -> Log.LogStr -> IO ()
logVerboseErr cfg msg =
  when (not (quiet cfg) && verbose cfg)
    $ traverse_ (applyLogger msg) (stderrLogger cfg)

applyLogger :: Log.LogStr -> Log.TimedFastLogger -> IO ()
applyLogger msg logger =
  logger (\time -> Log.toLogStr time <> "| " <> msg <> "\n")

logMatchedEndpoint :: Config -> Http.Method -> BS.ByteString -> Maybe Word -> Maybe LBS.ByteString -> IO ()
logMatchedEndpoint cfg reqMethod reqPath mStatusCode mRespBody =
  logInfo cfg $ maybe "200" Log.toLogStr mStatusCode
             <> " - [" <> Log.toLogStr reqMethod <> "] "
             <> Log.toLogStr reqPath
             <> if verbose cfg -- include response body if verbose
                then foldMap (\x -> ": " <> Log.toLogStr x) mRespBody
                else mempty

handleMatchedEndpoint
  :: Config
  -> (Maybe LBS.ByteString -> IO ())
  -> R.QueryParams
  -> Maybe Aeson.Value
  -> MVar FileCache
  -> R.MatchedEndpoint
  -> [ModifierWithId]
  -> IO Wai.Response
handleMatchedEndpoint cfg logSuccess queryParams mReqJson fileCacheMVar
          R.MkMatchedEndpoint{ R.responseBody, R.contentType, R.statusCode, R.pathParams, R.delayMillis }
          matchedModifiers = do
  let respHeaders =
        [ (Http.hContentType, TE.encodeUtf8 ct) | Just ct <- [contentType] ]
      respCode = case statusCode of
        Nothing -> Http.ok200
        Just sc ->
          case M.lookup (fromIntegral sc) allHttpStatuses of
            Nothing -> Http.mkStatus (fromIntegral sc) mempty
            Just c -> c

  let applyPatches r =
        case applyModifierPatches matchedModifiers r of
          Right patched -> pure patched
          Left err -> do
            logErr cfg $ "Failed to apply modifiers "
              <> Log.toLogStr (show (modifierId <$> matchedModifiers))
              <> ": " <> Log.toLogStr err
            pure r

  eRespLBS <- case responseBody of
    Template resp -> do
      r <- applyPatches . LBS.fromStrict $ TE.encodeUtf8 resp
      pure . Right $ Just r
    File file -> do
      eContent <- getFileCache fileCacheMVar file
      case eContent of
        Left (FileNotFound fileName) -> do
          let r = "File not found: " <> BS8.pack fileName
          logErr cfg $ "Failed to render response: " <> Log.toLogStr r
          pure . Left $ Wai.responseLBS Http.notFound404 [] r
        Left (InvalidMustacheTemplate err) -> do
          let r = "Invalid mustache template: " <> BS8.pack (show err)
          logErr cfg $ "Failed to render response: " <> Log.toLogStr r
          pure . Left $ Wai.responseLBS Http.status500 [] r
        Right content -> do
          r <- applyPatches
                . LBS.fromStrict . TE.encodeUtf8
                $ R.renderTemplate pathParams queryParams mReqJson content
          pure . Right $ Just r
    NoBody -> pure $ Right Nothing

  case eRespLBS of
    Left errResp -> pure errResp
    Right mResp -> do
      traverse_ (threadDelay . round . (* 1000)) delayMillis
      logSuccess mResp
      pure $ Wai.responseLBS respCode respHeaders (fold mResp)

allHttpStatuses :: M.Map Int Http.Status
allHttpStatuses = M.fromList $ (\x -> (Http.statusCode x, x)) <$> [minBound .. maxBound]

-- | Captures specified by the request matchers of matched modifiers, paired
-- with the path params extracted using each modifier's path.
modifierCaptures
  :: [T.Text]
  -> [ModifierWithId]
  -> [(CaptureRequest [JP.JSONPathElement], M.Map T.Text T.Text)]
modifierCaptures path modifiers =
  [ (capture, R.pathParamsFor (reqPath req) path)
  | MkModifier { matcher = ByRequest req } <- modifiers
  , Just capture <- [reqCaptureRequest req]
  ]

matchModifier
  :: RuleId
  -> R.RequestInfo
  -> [T.Text]
  -> ModifierWithId
  -> Bool
matchModifier ruleId reqInfo path modifier =
  case matcher modifier of
    ById rId -> rId == ruleId
    ByRequest req ->
      R.matchPath (reqPath req) path
      &&
      R.matchRequest reqInfo req

-- | Applies the patches of all matched modifiers to a JSON response body.
applyModifierPatches :: [ModifierWithId] -> LBS.ByteString -> Either String LBS.ByteString
applyModifierPatches [] bs = Right bs
applyModifierPatches modifiers bs =
  case Aeson.eitherDecode bs of
    Left err -> Left $ "Response body is not valid JSON: " <> err
    Right val ->
      case foldM (flip AD.patch) val (jsonPatch <$> modifiers) of
        Aeson.Error err -> Left err
        Aeson.Success patched -> Right $ Aeson.encode patched

-- | Get template file contents from cache or read from disk and add to cache
getFileCache
  :: MVar FileCache
  -> FilePath
  -> IO (Either RenderingError Stache.Template)
getFileCache fileCacheMVar file = do
  fileCache <- readMVar fileCacheMVar
  case M.lookup file fileCache of
    Nothing -> do
      exists <- Dir.doesFileExist file
      if not exists
      then pure . Left $ FileNotFound file
      else do
        eContent <- Stache.compileTemplate "" <$> T.readFile file
        case eContent of
          Left err -> pure . Left $ InvalidMustacheTemplate (show err)
          Right content -> do
            modifyMVar_ fileCacheMVar $ pure . M.insert file content
            pure $ Right content
    Just cached -> pure $ Right cached

data RenderingError
  = FileNotFound FilePath
  | InvalidMustacheTemplate String

jsonResponse
  :: Aeson.ToJSON body
  => body
  -> Wai.Response
jsonResponse body =
  Wai.responseLBS Http.ok200 [(Http.hContentType, "application/json")]
    $ Aeson.encode body
