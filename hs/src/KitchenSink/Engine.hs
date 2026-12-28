{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module KitchenSink.Engine where

import Options.Generic

import Control.Exception (IOException, bracket_, try)
import Control.Monad (when)
import Data.ByteString.Char8 qualified as ByteString
import Data.Maybe (isJust, isNothing)
import Data.Text as Text
import Data.Text.Encoding qualified as Text
import KitchenSink.Engine.Acme qualified as Acme
import KitchenSink.Engine.Auth (hashPassword)
import KitchenSink.Engine.ForwardAuth (ForwardAuthConfig (..))
import KitchenSink.Engine.Init qualified as Init
import KitchenSink.Engine.MultiSite qualified as MultiSite
import KitchenSink.Engine.NewArticle qualified as NewArticle
import KitchenSink.Engine.Produce qualified as Produce
import KitchenSink.Engine.RefreshHook (RefreshHookConfig (..))
import KitchenSink.Engine.Serve qualified as Serve
import KitchenSink.Prelude
import System.Exit (exitFailure)
import System.IO (hFlush, hIsTerminalDevice, hPutStr, hPutStrLn, hSetEcho, stderr, stdin)
import Prelude ((&&), (||))

data Action
    = Init
        { dir :: FilePath <?> "directory to create the new site in"
        , force :: Bool <?> "overwrite if directory already exists and is non-empty"
        }
    | Produce
        { srcDir :: FilePath <?> "source directory"
        , outDir :: Maybe FilePath <?> "output directory"
        , ksFile :: Maybe FilePath <?> "kitchen-sink.json file"
        , var :: [Text] <?> "variables in --var varname=value format"
        , abortOnError :: Bool <?> "stop at the first target that fails (default: report it, produce the rest, exit non-zero)"
        }
    | Serve
        { srcDir :: FilePath <?> "source directory"
        , outDir :: Maybe FilePath <?> "output directory"
        , ksFile :: Maybe FilePath <?> "kitchen-sink.json file"
        , servMode :: Serve.ServMode <?> "SERVE|DEV"
        , var :: [Text] <?> "variables in --var varname=value format"
        , httpPort :: Maybe Int <?> "port-num"
        , httpsPort :: Maybe Int <?> "port-num"
        , tlsKeyFile :: Maybe FilePath <?> "tls-private-key"
        , tlsCertFile :: Maybe FilePath <?> "tls-certificate"
        , dynamic :: Bool <?> "opt-in to request-time dynamic pages (SQLPage-style routes/sql-datasets), see kitchen-sink.json's datasources"
        , acmeDomain :: [Text] <?> "domain to obtain an ACME certificate for, see --acmeChallenge (repeatable; HTTPS then defaults to port 443)"
        , acmeContact :: [Text] <?> "contact of the ACME account, e.g. certmaster@example.com (repeatable)"
        , acmeDirectory :: Maybe Text <?> "ACME server: letsencrypt | letsencrypt-staging | directory URL (required with ACME certificates)"
        , acmeStateDir :: Maybe FilePath <?> "where the ACME account key, keys and certificates are stored (default: ./acme-state)"
        , acmeChallenge :: Maybe Text <?> "ACME challenge type: tls-alpn-01 (default; answered on HTTPS port 443) | http-01 (answered on HTTP port 80, then the HTTP port's default)"
        , forwardAuthUrl :: Maybe Text <?> "auth service checked before serving every request (Traefik ForwardAuth / nginx auth_request style): 2xx serves, any other answer is relayed, unreachable gives a 503"
        , forwardAuthHeader :: [Text] <?> "header copied from a 2xx forward-auth answer onto the request, e.g. X-Forwarded-User (repeatable)"
        , forwardAuthExempt :: [Text] <?> "path prefix served without the forward-auth call, matched at segment boundaries, e.g. /api/oauth2/ for oauth2-proxy's own routes (repeatable)"
        , refreshCommand :: Maybe Text <?> "shell command a POST on the refresh hook runs in the background (debounced, never overlapping), e.g. one that pulls the site's repository; turns the hook on"
        , refreshPath :: Maybe Text <?> "path of the refresh hook (default /_kitchen-sink/refresh); answered before forward-auth"
        , refreshTokenFile :: Maybe FilePath <?> "file holding a bearer token that authorizes a refresh (Authorization: Bearer <token>)"
        , refreshGithubSecretFile :: Maybe FilePath <?> "file holding a GitHub webhook secret: a push signed with it (X-Hub-Signature-256) to the watched ref triggers a refresh"
        , refreshGitRef :: Maybe Text <?> "branch, tag or refs/... name whose GitHub pushes trigger a refresh (default: the repository's default branch)"
        , refreshDebounce :: Maybe Int <?> "seconds between a trigger and the refresh, triggers in between coalesce (default 2)"
        }
    | NewArticle
        { srcDir :: FilePath <?> "source directory"
        , title :: Text <?> "article title"
        , layout :: Maybe Text <?> "layout name (default: article)"
        , author :: Maybe Text <?> "author name"
        }
    | MultiSite
        { configFile :: FilePath <?> "multisite config file (JSON)"
        , var :: [Text] <?> "variables in --var varname=value format"
        , httpPort :: Maybe Int <?> "port-num"
        , httpsPort :: Maybe Int <?> "port-num"
        , tlsKeyFile :: Maybe FilePath <?> "tls-private-key"
        , tlsCertFile :: Maybe FilePath <?> "tls-certificate"
        , proxyingTimeout :: Maybe Int <?> "proxy-timeout-microsecs"
        , acmeContact :: [Text] <?> "contact of the ACME account, e.g. certmaster@example.com (repeatable)"
        , acmeDirectory :: Maybe Text <?> "ACME server: letsencrypt | letsencrypt-staging | directory URL (required with ACME certificates)"
        , acmeStateDir :: Maybe FilePath <?> "where the ACME account key, keys and certificates are stored (default: ./acme-state)"
        , acmeChallenge :: Maybe Text <?> "ACME challenge type: tls-alpn-01 (default; answered on HTTPS port 443) | http-01 (answered on HTTP port 80, then the HTTP port's default)"
        }
    | HashPassword
        { password :: Maybe Text <?> "plaintext password to hash for kitchen-sink.json's auth.provider.users[].passwordHash (default: asked for on the terminal, or read from the first line of the standard input)"
        }
    deriving (Generic, Show)

instance ParseRecord Action

defaultMain :: IO ()
defaultMain = do
    cmd <- getRecord "kitchen-sink"
    case cmd of
        Init a b ->
            let (a', b') = coerce (a, b)
             in Init.run (Init.Args a' b')
        Produce a b c vars d ->
            let (a', b', c', d') = coerce (a, b, c, d)
             in Produce.run (Produce.Args a' b' c' (parseVars (coerce vars)) d')
        Serve _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ authUrl _ authExempt _ _ _ _ _ _
            | isNothing (unHelpful authUrl) && unHelpful authExempt /= [] -> do
                hPutStrLn stderr "--forwardAuthExempt needs --forwardAuthUrl"
                exitFailure
        Serve _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ rCmd rPath rTok rGh rRef rDeb
            | isNothing (unHelpful rCmd)
                && (isJust (unHelpful rPath) || isJust (unHelpful rTok) || isJust (unHelpful rGh) || isJust (unHelpful rRef) || isJust (unHelpful rDeb)) -> do
                hPutStrLn stderr "the --refresh* options need --refreshCommand"
                exitFailure
        Serve a b c d vars e f g h i acmeDoms contacts dir state chal authUrl authHeaders authExempt rCmd rPath rTok rGh rRef rDeb ->
            let (a', b', c', d', e', f', g', h', i') = coerce (a, b, c, d, e, f, g, h, i)
                fwdAuth = (\u -> ForwardAuthConfig u (Just (coerce authHeaders)) Nothing (Just (coerce authExempt))) <$> coerce authUrl
                refresh = (\command -> RefreshHookConfig command(coerce rPath) (coerce rTok) (coerce rGh) (coerce rRef) (coerce rDeb)) <$> coerce rCmd
             in Serve.run (Serve.Args a' b' c' d' (parseVars (coerce vars)) e' f' g' h' i' (coerce acmeDoms) (acmeOptions contacts dir state chal) fwdAuth refresh)
        NewArticle a b c d ->
            let (a', b', c', d') = coerce (a, b, c, d)
             in NewArticle.run (NewArticle.Args a' b' c' d')
        MultiSite a vars b c d e f contacts dir state chal ->
            let (a', b', c', d', e', f') = coerce (a, b, c, d, e, f)
             in MultiSite.run (MultiSite.Args a' (parseVars (coerce vars)) b' c' d' e' f' (acmeOptions contacts dir state chal))
        HashPassword a -> do
            plaintext <- maybe readPassword pure (unHelpful a)
            hashed <- hashPassword plaintext
            putStrLn (Text.unpack hashed)
  where
    -- off the command line, which other users of the machine can see
    readPassword :: IO Text
    readPassword = do
        interactive <- hIsTerminalDevice stdin
        when interactive $ hPutStr stderr "Password: " >> hFlush stderr
        line <- try @IOException (if interactive then withoutEcho (ByteString.hGetLine stdin) else ByteString.hGetLine stdin)
        when interactive $ hPutStrLn stderr ""
        case fmap Text.decodeUtf8' line of
            Right (Right pwd) | not (Text.null (stripCR pwd)) -> pure (stripCR pwd)
            _ -> do
                hPutStrLn stderr "hashpassword: no password given (or not UTF-8 text)"
                exitFailure

    stripCR = Text.dropWhileEnd (== '\r')

    withoutEcho = bracket_ (hSetEcho stdin False) (hSetEcho stdin True)

    acmeOptions contacts dir state chal = Acme.AcmeOptions (coerce dir) (coerce contacts) (coerce state) (coerce chal)

    parseVars :: [Text] -> [(Text, Text)]
    parseVars xs = fmap parseVar xs

    parseVar :: Text -> (Text, Text)
    parseVar txt =
        let (k, v) = Text.breakOn "=" txt
         in (k, Text.drop 1 v)
