module KitchenSink.Layout.Blog.Metadata (
    MetaData (..),
    HomeLinkSpec (..),
    defaultHomeLink,
    MenuItem (..),
    FooterColumn (..),
    FooterSpec (..),
    SeoSpec (..),
    PublisherSpec (..),
    defaultSeoSpec,
    siteRootUrl,
    isSiteIndexPath,
    canonicalPath,
    siteUrlFor,
    epochUTCTime,
) where

import Data.Text qualified as Text
import Data.Time.Calendar.OrdinalDate (fromOrdinalDate)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Lucid.Base qualified as Lucid
import Prelude ((&&))

import KitchenSink.Layout.Blog.Extensions (Article, Assembler)
import KitchenSink.Prelude

data MetaData = MetaData
    { now :: UTCTime
    , baseTitle :: Text
    , publishBaseURL :: Text
    , twitterSiteLogin :: Maybe Text
    , extraHeaders :: Article [Text] -> Assembler (Lucid.Html ())
    , externalKitchenSinkURLs :: [Text]
    , pathPrefix :: Text
    , homeLinkSpec :: HomeLinkSpec
    , menuSpec :: [MenuItem]
    , footerSpec :: Maybe FooterSpec
    , seoSpec :: SeoSpec
    }

-- | How the top-left link back to the site root is rendered.
data HomeLinkSpec = HomeLinkSpec
    { homeLabel :: Text
    , homeIcon :: Maybe Text
    -- ^ image URL, relative to the site (the 'pathPrefix' is applied to a root-relative one)
    }

-- | An entry of the header menu (or a link of a footer column). URLs may be
-- root-relative, in which case the 'pathPrefix' is applied when rendering.
data MenuItem = MenuItem
    { menuLabel :: Text
    , menuUrl :: Text
    , menuChildren :: [MenuItem]
    }

data FooterColumn = FooterColumn
    { footerHeading :: Maybe Text
    , footerLinks :: [MenuItem]
    }

data FooterSpec = FooterSpec
    { footerColumns :: [FooterColumn]
    , footerLegal :: Maybe Text
    }

-- | Site-level structured data and canonical-URL choices (search engines).
data SeoSpec = SeoSpec
    { seoCanonicalRoot :: Bool
    -- ^ the site index is canonically the site root (@\/@), not @\/index.html@
    , seoWebsiteNode :: Bool
    -- ^ the index page's JSON-LD carries a @WebSite@ node
    , seoPublisher :: Maybe PublisherSpec
    -- ^ extra fields of the JSON-LD @publisher@ (and an @Organization@ node on the index)
    }

-- | The configured publisher organization. The name is always the site title.
data PublisherSpec = PublisherSpec
    { publisherUrl :: Maybe Text
    -- ^ defaults to the site root URL
    , publisherLogo :: Maybe Text
    -- ^ image URL; a root-relative one is made absolute against the site
    , publisherLegalName :: Maybe Text
    , publisherEmail :: Maybe Text
    , publisherSameAs :: [Text]
    }

-- | Nothing configured: pages render as they always did.
defaultSeoSpec :: SeoSpec
defaultSeoSpec = SeoSpec False False Nothing

-- | The absolute URL of the site root (publish URL, then base path, then @\/@).
siteRootUrl :: MetaData -> Text
siteRootUrl md = publishBaseURL md <> pathPrefix md <> "/"

-- | Whether a destination URL is the site index (@<basePath>\/index.html@).
isSiteIndexPath :: MetaData -> Text -> Bool
isSiteIndexPath md p = p == pathPrefix md <> "/index.html"

{- | The canonical path of a destination URL: the site index is the site root
when 'seoCanonicalRoot' is set, every other path is itself.
-}
canonicalPath :: MetaData -> Text -> Text
canonicalPath md p
    | seoCanonicalRoot (seoSpec md) && isSiteIndexPath md p = pathPrefix md <> "/"
    | otherwise = p

{- | An absolute URL for a configured link: a root-relative one (@\/x@) gets
the publish URL and base path, anything else is kept as is.
-}
siteUrlFor :: MetaData -> Text -> Text
siteUrlFor md u
    | "/" `Text.isPrefixOf` u = publishBaseURL md <> pathPrefix md <> u
    | otherwise = u

defaultHomeLink :: HomeLinkSpec
defaultHomeLink = HomeLinkSpec "Home" Nothing

epochUTCTime :: UTCTime
epochUTCTime = UTCTime (fromOrdinalDate 1970 1) (secondsToDiffTime 0)
