{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Certificates obtained from an ACME server (e.g. Let's Encrypt) for the
HTTPS server of @serve@ and @multisite@, with one of two challenge types
(@--acmeChallenge@):

* TLS-ALPN-01 (RFC-8737, the default): the ACME server validates a domain by
  opening a TLS connection to port 443 with the @acme-tls/1@ protocol; the
  HTTPS server answers it from a 'TlsAlpn01Store' (see 'withAcmeChallenges'),
  so no port 80 is needed.
* HTTP-01 (RFC-8555 section 8.3): the ACME server fetches
  @http:\/\/{domain}\/.well-known\/acme-challenge\/{token}@ on port 80; the
  HTTP server answers it from a 'ChallengeStore' (see 'acmeHttp01Middleware'),
  so port 80 must be reachable. Useful behind a TLS-terminating load balancer
  or a port forward that does not pass @acme-tls/1@ through.

A certificate manager (from acme-not-a-joke-warp) obtains one certificate per
domain when the daemon starts, stores keys and certificates on disk, renews
them before they expire, and hands them to the running server, which presents
them at the next handshake without a restart.
-}
module KitchenSink.Engine.Acme (
    AcmeOptions (..),
    AcmeChallenge (..),
    parseAcmeChallenge,
    acmeChallengeName,
    Acme,
    acmeDomains,
    acmeChallenge,
    acmeHttp01Middleware,
    setupAcme,
    setupAcmeOrExit,
    runAcme,
    acmeTlsSettings,
    withAcmeChallenges,
    acmeSniCredentials,
    servesDomain,
    resolveDirectory,
    defaultStateDir,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text qualified as Text
import Network.TLS qualified as TLS
import Network.Wai (Middleware)
import Network.Wai.Handler.WarpTLS qualified as WarpTLS
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import Prelude (id, (||))

import Acme.NotAJoke.LetsEncrypt (letsencryptv2, staging_letsencryptv2)
import Acme.NotAJoke.Wai.Http01 (ChallengeStore, http01Middleware, newChallengeStore)
import Acme.NotAJoke.Wai.TlsAlpn01 (TlsAlpn01Store, newTlsAlpn01Store, withTlsAlpn01)
import Acme.NotAJoke.Wai.WarpTLS (CertificateStore, liveTlsSettings, newCertificateStore, sniCredentials)
import Acme.NotAJoke.Warp.CertificateManager (
    CertificateManager,
    acmeIssuer,
    acmeTlsAlpn01Issuer,
    defaultAcmeSettings,
    defaultManagerSettings,
    newCertificateManager,
    runCertificateManager,
 )

import KitchenSink.Prelude

-- | How to reach the ACME server, shared by every domain of a daemon.
data AcmeOptions = AcmeOptions
    { directory :: Maybe Text
    {- ^ @letsencrypt@, @letsencrypt-staging@, or the URL of the directory of
    another ACME server. Required: there is no default, so that nobody gets
    staging certificates (untrusted) or hits production rate limits by
    accident.
    -}
    , contacts :: [Text]
    -- ^ contacts of the ACME account, @mailto:@ is added to bare addresses
    , stateDir :: Maybe FilePath
    -- ^ where the account key, the keys and the certificates live, see 'defaultStateDir'
    , challengeType :: Maybe Text
    -- ^ @tls-alpn-01@ (default) or @http-01@, see 'parseAcmeChallenge'
    }
    deriving (Show)

-- | How the ACME server validates that the daemon serves a domain.
data AcmeChallenge
    = -- | answered by the HTTPS server, on port 443
      TlsAlpn01
    | -- | answered by the HTTP server, on port 80
      Http01
    deriving (Eq, Show)

-- | Reads @tls-alpn-01@ or @http-01@ (case-insensitive).
parseAcmeChallenge :: Text -> Either String AcmeChallenge
parseAcmeChallenge txt =
    case Text.toLower (Text.strip txt) of
        "tls-alpn-01" -> Right TlsAlpn01
        "http-01" -> Right Http01
        _ -> Left ("unknown ACME challenge " <> show txt <> ": use tls-alpn-01 or http-01")

-- | The name of a challenge type, as 'parseAcmeChallenge' reads it.
acmeChallengeName :: AcmeChallenge -> Text
acmeChallengeName TlsAlpn01 = "tls-alpn-01"
acmeChallengeName Http01 = "http-01"

-- | Where the challenges being validated are answered from.
data Challenges
    = TlsAlpn01Challenges TlsAlpn01Store
    | Http01Challenges ChallengeStore

-- | The running parts: challenge store, certificate store and their manager.
data Acme = Acme
    { domains :: NonEmpty Text
    , challenges :: Challenges
    , certificates :: CertificateStore
    , manager :: CertificateManager
    }

-- | The domains certificates are obtained for, lower-cased.
acmeDomains :: Acme -> NonEmpty Text
acmeDomains acme = acme.domains

-- | The challenge type the domains are validated with.
acmeChallenge :: Acme -> AcmeChallenge
acmeChallenge acme = case acme.challenges of
    TlsAlpn01Challenges _ -> TlsAlpn01
    Http01Challenges _ -> Http01

-- | Where state is kept when @--acmeStateDir@ is not given (relative to the working directory).
defaultStateDir :: FilePath
defaultStateDir = "acme-state"

{- | Prepares a manager for some domains: one certificate per domain, the
first one also being presented to clients asking for no name or an unknown
one. Nothing is requested before 'runAcme'.
-}
setupAcme :: AcmeOptions -> NonEmpty Text -> IO (Either String Acme)
setupAcme opts names =
    case (,) <$> (resolveDirectory =<< maybe (Left missingDirectory) Right opts.directory) <*> maybe (Right TlsAlpn01) parseAcmeChallenge opts.challengeType of
        Left err -> pure (Left err)
        Right (url, challenge) -> do
            let dir = fromMaybe defaultStateDir opts.stateDir
            let lowered = NonEmpty.nub (fmap Text.toLower names)
            certs <- newCertificateStore
            let acmeSettings = defaultAcmeSettings url (dir </> "account.jwk") (fmap asContact opts.contacts)
            (challenges, issuer) <- case challenge of
                TlsAlpn01 -> do
                    store <- newTlsAlpn01Store
                    pure (TlsAlpn01Challenges store, acmeTlsAlpn01Issuer acmeSettings store)
                Http01 -> do
                    store <- newChallengeStore
                    pure (Http01Challenges store, acmeIssuer acmeSettings store)
            created <- newCertificateManager (defaultManagerSettings lowered dir) issuer certs
            pure $ fmap (Acme lowered challenges certs) created
  where
    missingDirectory =
        "ACME needs a directory: --acmeDirectory letsencrypt, letsencrypt-staging, or the URL of an ACME directory"

    asContact :: Text -> Text
    asContact c
        | ":" `Text.isInfixOf` c = c
        | otherwise = "mailto:" <> c

-- | 'setupAcme', printing the error and exiting on failure.
setupAcmeOrExit :: AcmeOptions -> NonEmpty Text -> IO Acme
setupAcmeOrExit opts names = do
    res <- setupAcme opts names
    case res of
        Left err -> do
            hPutStrLn stderr ("acme: " <> err)
            exitFailure
        Right acme -> do
            hPutStrLn stderr ("acme: managing certificates for " <> Text.unpack (Text.intercalate ", " (NonEmpty.toList acme.domains)) <> " (" <> Text.unpack (acmeChallengeName (acmeChallenge acme)) <> ")")
            pure acme

{- | The base URL acme-not-a-joke wants (ending with @/@, @directory@ gets
appended to it) from a well-known name or a directory URL.
-}
resolveDirectory :: Text -> Either String Text
resolveDirectory txt =
    case Text.strip txt of
        "letsencrypt" -> Right letsencryptv2
        "letsencrypt-staging" -> Right staging_letsencryptv2
        url
            | "https://" `Text.isPrefixOf` url || "http://" `Text.isPrefixOf` url ->
                Right $ case Text.stripSuffix "directory" url of
                    Just base | "/" `Text.isSuffixOf` base -> base
                    _ | "/" `Text.isSuffixOf` url -> url
                    _ -> url <> "/"
            | otherwise ->
                Left ("unknown ACME directory " <> show url <> ": use letsencrypt, letsencrypt-staging, or an http(s) URL")

{- | Obtains, stores and renews the certificates, forever. Failures are
logged on stderr and retried later; they never stop the daemon.
-}
runAcme :: Acme -> IO ()
runAcme acme = runCertificateManager acme.manager

{- | warp-tls settings presenting the managed certificates and answering the
TLS-ALPN-01 challenges (if that is the challenge type): what @serve@ uses.
-}
acmeTlsSettings :: Acme -> WarpTLS.TLSSettings
acmeTlsSettings acme = withAcmeChallenges acme (liveTlsSettings acme.certificates)

{- | Makes settings answer the TLS-ALPN-01 challenges. Apply it last: it
takes over the protocol choice and wraps the server name hook already set.
Leaves the settings alone with HTTP-01 challenges.
-}
withAcmeChallenges :: Acme -> WarpTLS.TLSSettings -> WarpTLS.TLSSettings
withAcmeChallenges acme = case acme.challenges of
    TlsAlpn01Challenges store -> withTlsAlpn01 store
    Http01Challenges _ -> id

{- | Answers @GET \/.well-known\/acme-challenge\/{token}@ for the HTTP-01
challenges being validated, passing every other request (and unknown tokens)
to the application. Apply it outermost, before anything that could refuse or
redirect the request (forward-auth, routing). The identity with TLS-ALPN-01
challenges.
-}
acmeHttp01Middleware :: Acme -> Middleware
acmeHttp01Middleware acme = case acme.challenges of
    Http01Challenges store -> http01Middleware store
    TlsAlpn01Challenges _ -> id

{- | The managed credential for a server name: the one of that name, else the
one of the first domain (possibly none yet, until it is obtained).
-}
acmeSniCredentials :: Acme -> Maybe TLS.HostName -> IO TLS.Credentials
acmeSniCredentials acme = sniCredentials acme.certificates

-- | Whether a server name is one of the managed domains (case-insensitive).
servesDomain :: Acme -> TLS.HostName -> Bool
servesDomain acme name = Text.toLower (Text.pack name) `elem` acme.domains
