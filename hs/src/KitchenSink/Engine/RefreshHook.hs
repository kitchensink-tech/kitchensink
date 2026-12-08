{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A refresh hook: an authenticated @POST@ endpoint that runs a command (e.g.
the podman image's @ks-site-sync@, which pulls the site's repository) in the
background. It is how a push to the site's repository reaches a running
@serve@: either GitHub calls it directly (a webhook), or something else that
received the push (e.g. salmon) does.

* Only @POST@ on the configured path is answered here; every other request
  goes on to the site. The hook is answered before forward-auth: its callers
  authenticate with the hook's own secrets, not with a browser session, so it
  needs no forward-auth exemption.
* A request is authorized by either secret that is configured:

    * @Authorization: Bearer <token>@, with the token from 'tokenFile': the
      refresh is scheduled, whatever the body;
    * an @X-Hub-Signature-256@ header holding the HMAC-SHA256 of the body
      under the GitHub webhook secret from 'githubSecretFile'. Then the
      @X-GitHub-Event@ header decides: @ping@ answers 200, a @push@ to the
      watched ref schedules the refresh, and anything else (another ref, a
      branch deletion, another event) is acknowledged with a 202 and ignored.

  Anything else gets a 401. Both secrets are compared in constant time.
* The watched ref is 'gitRef': a full @refs/...@ name, or a branch or tag
  name (matching @refs/heads/<name>@ or @refs/tags/<name>@). Without one, a
  push to the repository's default branch (from the payload) triggers.
* Refreshes are debounced and never overlap: the command runs
  'debounceSeconds' after a trigger, all triggers within that window give one
  run, and triggers during a run give at most one more run once it ends. The
  answer (202) does not wait for the command, whose output goes to the
  daemon's own stdout/stderr.
-}
module KitchenSink.Engine.RefreshHook (
    RefreshHookConfig (..),
    RefreshHook,
    defaultRefreshPath,
    defaultDebounceSeconds,
    initRefreshHook,
    refreshHookMiddleware,
    runRefreshWorker,
    GitHubDecision (..),
    githubDecision,
    githubSignature,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, takeMVar, tryPutMVar, tryTakeMVar)
import Control.Exception (IOException, try)
import Control.Monad (forever, mfilter, when)
import Crypto.Hash.Algorithms (SHA256)
import Crypto.MAC.HMAC qualified as HMAC
import Data.Aeson ((.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteArray qualified as ByteArray
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LByteString
import Data.List qualified as List
import Data.Maybe (fromMaybe, isNothing)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Network.HTTP.Types (HeaderName, Status, status200, status202, status400, status401, status405, status413)
import Network.Wai qualified as Wai
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Process qualified as Process
import Prelude ((&&), (*), (+), (<), (>))

import KitchenSink.Engine.ForwardAuth (parseExemptPrefix)
import KitchenSink.Prelude

-- | What to run, where, and who may ask; see the module header.
data RefreshHookConfig = RefreshHookConfig
    { command :: Text
    -- ^ a shell command (@/bin/sh -c@), e.g. @ks-site-sync@
    , path :: Maybe Text
    -- ^ where the hook answers (absent: 'defaultRefreshPath')
    , tokenFile :: Maybe FilePath
    -- ^ file holding the bearer token
    , githubSecretFile :: Maybe FilePath
    -- ^ file holding the GitHub webhook secret
    , gitRef :: Maybe Text
    -- ^ the ref whose GitHub pushes trigger (absent: the default branch)
    , debounceSeconds :: Maybe Int
    -- ^ (absent: 'defaultDebounceSeconds')
    }
    deriving (Show)

defaultRefreshPath :: Text
defaultRefreshPath = "/_kitchen-sink/refresh"

defaultDebounceSeconds :: Int
defaultDebounceSeconds = 2

-- | A checked 'RefreshHookConfig', with its secrets read.
data RefreshHook = RefreshHook
    { segments :: [Text]
    , hookCommand :: Text
    , token :: Maybe ByteString
    , githubSecret :: Maybe ByteString
    , watchedRef :: Maybe Text
    , debounceMicros :: Int
    , pending :: MVar ()
    -- ^ full when a refresh is due
    }

{- | Checks the configuration and reads the secrets once, at startup: a hook
nobody could call, or a secret file that cannot be read, stops the daemon.
-}
initRefreshHook :: RefreshHookConfig -> IO RefreshHook
initRefreshHook cfg = do
    let pathTxt = fromMaybe defaultRefreshPath cfg.path
    segs <- case parseExemptPrefix pathTxt of
        Left err -> die ("invalid path " <> show pathTxt <> ": " <> err)
        Right segs -> pure segs
    when (Text.null (Text.strip cfg.command)) $ die "the command is empty"
    when (isNothing cfg.tokenFile && isNothing cfg.githubSecretFile) $
        die "needs a token file or a GitHub webhook secret file: nobody could call it"
    tok <- traverse (readSecret "token") cfg.tokenFile
    secret <- traverse (readSecret "GitHub webhook secret") cfg.githubSecretFile
    let debounce = fromMaybe defaultDebounceSeconds cfg.debounceSeconds
    when (debounce < 0) $ die "the debounce delay must not be negative"
    var <- newEmptyMVar
    pure $
        RefreshHook
            { segments = segs
            , hookCommand = cfg.command
            , token = tok
            , githubSecret = secret
            , watchedRef = mfilter (not . Text.null) (Text.strip <$> cfg.gitRef)
            , debounceMicros = debounce * 1000000
            , pending = var
            }
  where
    die :: String -> IO a
    die msg = hPutStrLn stderr ("refresh hook: " <> msg) >> exitFailure

    readSecret :: String -> FilePath -> IO ByteString
    readSecret what file = do
        content <- try @IOException (ByteString.readFile file)
        case Char8.strip <$> content of
            Left err -> die ("cannot read the " <> what <> " file " <> file <> ": " <> show err)
            Right s
                | ByteString.null s -> die ("the " <> what <> " file " <> file <> " is empty")
                | otherwise -> pure s

-- | Runs the refreshes the hook schedules; never returns.
runRefreshWorker :: RefreshHook -> IO ()
runRefreshWorker hook = forever $ do
    takeMVar hook.pending
    threadDelay hook.debounceMicros
    -- triggers that arrived during the debounce window are this run's
    _ <- tryTakeMVar hook.pending
    log ("running " <> Text.unpack hook.hookCommand)
    result <- try @IOException $ do
        let process = (Process.shell (Text.unpack hook.hookCommand)){Process.std_in = Process.NoStream}
        Process.withCreateProcess process (\_ _ _ ph -> Process.waitForProcess ph)
    case result of
        Left err -> log ("could not run the command: " <> show err)
        Right ExitSuccess -> log "refresh done"
        Right (ExitFailure n) -> log ("the command failed with status " <> show n)

log :: String -> IO ()
log msg = hPutStrLn stderr ("refresh hook: " <> msg)

-- | Answers the hook's path, see the module header; passes the rest on.
refreshHookMiddleware :: RefreshHook -> Wai.Middleware
refreshHookMiddleware hook app req respond
    | List.dropWhileEnd Text.null (Wai.pathInfo req) /= hook.segments = app req respond
    | Wai.requestMethod req /= "POST" =
        respond $ answerWith status405 [("Allow", "POST")] "use POST"
    | otherwise = do
        mbody <- readBodyUpTo maxBodyBytes req
        case mbody of
            Nothing -> respond $ answer status413 "payload too large"
            Just body
                | bearerMatches -> do
                    schedule "bearer token"
                    respond $ answer status202 "refresh scheduled"
                | signatureMatches body ->
                    case githubDecision hook.watchedRef (header "X-GitHub-Event") body of
                        GitHubPing -> respond $ answer status200 "pong"
                        GitHubRefresh why -> do
                            schedule why
                            respond $ answer status202 "refresh scheduled"
                        GitHubIgnore why -> respond $ answer status202 ("ignored: " <> why)
                        GitHubMalformed why -> respond $ answer status400 why
                | otherwise -> do
                    log "refused a request without a valid token or signature"
                    respond $ answerWith status401 [("WWW-Authenticate", "Bearer")] "unauthorized"
  where
    header name = List.lookup name (Wai.requestHeaders req)

    bearerMatches = case (hook.token, header "Authorization") of
        (Just tok, Just value)
            | Just given <- ByteString.stripPrefix "Bearer " value ->
                ByteArray.constEq (Char8.strip given) tok
        _ -> False

    signatureMatches body = case (hook.githubSecret, header "X-Hub-Signature-256") of
        (Just secret, Just given) -> ByteArray.constEq given (githubSignature secret body)
        _ -> False

    schedule :: Text -> IO ()
    schedule why = do
        log ("refresh requested (" <> Text.unpack why <> ")")
        void $ tryPutMVar hook.pending ()

    answer status = answerWith status []
    answerWith :: Status -> [(HeaderName, ByteString)] -> Text -> Wai.Response
    answerWith status extra msg =
        Wai.responseLBS
            status
            (("Content-Type", "text/plain; charset=utf-8") : extra)
            (LByteString.fromStrict (Text.encodeUtf8 (msg <> "\n")))

-- | GitHub push payloads are well below this; larger bodies are refused.
maxBodyBytes :: Int
maxBodyBytes = 5 * 1024 * 1024

readBodyUpTo :: Int -> Wai.Request -> IO (Maybe ByteString)
readBodyUpTo limit req = go 0 []
  where
    go :: Int -> [ByteString] -> IO (Maybe ByteString)
    go size acc = do
        chunk <- Wai.getRequestBodyChunk req
        if ByteString.null chunk
            then pure (Just (ByteString.concat (List.reverse acc)))
            else
                let size' = size + ByteString.length chunk
                 in if size' > limit then pure Nothing else go size' (chunk : acc)

-- | The @X-Hub-Signature-256@ value GitHub sends for a body.
githubSignature :: ByteString -> ByteString -> ByteString
githubSignature secret body =
    "sha256=" <> convertToBase Base16 (HMAC.hmac secret body :: HMAC.HMAC SHA256)

-- | What a correctly signed GitHub delivery asks for.
data GitHubDecision
    = GitHubPing
    | GitHubRefresh Text
    | GitHubIgnore Text
    | GitHubMalformed Text
    deriving (Eq, Show)

{- | Decides on a signed GitHub delivery from the watched ref (see
'RefreshHookConfig'), the @X-GitHub-Event@ header and the body.
-}
githubDecision :: Maybe Text -> Maybe ByteString -> ByteString -> GitHubDecision
githubDecision watched event body = case event of
    Just "ping" -> GitHubPing
    Just "push" -> case Aeson.decodeStrict body >>= Aeson.parseMaybe pushFields of
        Nothing -> GitHubMalformed "not a JSON push payload (set the webhook's content type to application/json)"
        Just (ref, deleted, defaultBranch)
            | deleted == Just True -> GitHubIgnore ("deletion of " <> ref)
            | ref `List.elem` wanted defaultBranch -> GitHubRefresh ("GitHub push to " <> ref)
            | List.null (wanted defaultBranch) -> GitHubIgnore "no ref to watch: the payload names no default branch"
            | otherwise -> GitHubIgnore ("push to " <> ref <> ", watching " <> Text.intercalate " or " (wanted defaultBranch))
    Just other -> GitHubIgnore ("event " <> Text.decodeUtf8Lenient other)
    Nothing -> GitHubMalformed "no X-GitHub-Event header"
  where
    pushFields :: Aeson.Value -> Aeson.Parser (Text, Maybe Bool, Maybe Text)
    pushFields = Aeson.withObject "push" $ \o -> do
        ref <- o .: "ref"
        deleted <- o .:? "deleted"
        repo <- o .:? "repository"
        defaultBranch <- maybe (pure Nothing) (Aeson.withObject "repository" (.:? "default_branch")) repo
        pure (ref, deleted, defaultBranch)

    wanted :: Maybe Text -> [Text]
    wanted defaultBranch = case watched of
        Just r
            | "refs/" `Text.isPrefixOf` r -> [r]
            | otherwise -> ["refs/heads/" <> r, "refs/tags/" <> r]
        Nothing -> maybe [] (\b -> ["refs/heads/" <> b]) defaultBranch
