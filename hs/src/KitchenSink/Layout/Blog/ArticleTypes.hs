module KitchenSink.Layout.Blog.ArticleTypes where

import Data.List qualified as List

import KitchenSink.Core.Assembler (runAssembler)
import KitchenSink.Core.Assembler.Sections
import KitchenSink.Core.Build.Site qualified as Site
import KitchenSink.Core.Section hiding (Section)
import KitchenSink.Layout.Blog.Extensions (Article, AssemblerError, Section)
import KitchenSink.Prelude
import Prelude ((&&), (||))

-- | Internal relay type for picking a given rendering function.
data ArticleLayout
    = UnknownLayout Text
    | ErrorLayout AssemblerError
    | PublishedArticle
    | ChromelessArticle
    | UpcomingArticle
    | ArchivedArticle
    | IndexPage
    | TopicListingTemplate
    | HashTagListingTemplate
    | GlossaryPage
    | SinglePageApp
    | ImageGallery
    | VariousListing
    | DocumentationPage
    | CorporatePage
    | DynamicPage
    | NotFoundPage
    deriving (Show, Eq)

{- | Layouts that never get an ordinary static article target: the
consolidated listings (topics, hashtags, glossary) are built from the whole
site by dedicated targets instead, and 'DynamicPage' is request-time-only
(see "KitchenSink.Engine.Dynamic") so it has no static rendering at all --
'produce' and the dev-server's @\/dev\/targets@ simply skip it.
-}
isSpecialLayout :: ArticleLayout -> Bool
isSpecialLayout l = l `List.elem` [TopicListingTemplate, HashTagListingTemplate, GlossaryPage, DynamicPage]

{- | Layouts whose page is a piece of writing (with an author and, usually, a
date), as opposed to a page of the site itself (home page, landing page,
listing, application...). The page metadata (OpenGraph type, JSON-LD) follows
this split. An unknown layout or an unreadable build-info renders with the
default article layout, hence counts as one.
-}
isArticleLikeLayout :: ArticleLayout -> Bool
isArticleLikeLayout l = case l of
    PublishedArticle -> True
    ChromelessArticle -> True
    UpcomingArticle -> True
    ArchivedArticle -> True
    DocumentationPage -> True
    UnknownLayout _ -> True
    ErrorLayout _ -> True
    _ -> False

layoutNameFor :: Article [Text] -> ArticleLayout
layoutNameFor art =
    case runAssembler (json @() @BuildInfoData art isBuildInfo) of
        Left err -> ErrorLayout err
        Right s ->
            let binfo = extract s
             in case publicationStatus binfo of
                    Nothing -> effectiveLayout Public (layout binfo)
                    Just status -> effectiveLayout status (layout binfo)

{- | Whether a section was left for request time. "KitchenSink.Engine.SiteLoader"
evaluates every tramaj section into a concrete format, but for a page with a
@route@: there they stay as they were written, and nothing static can render
them.
-}
isLeftForRequest :: Section a -> Bool
isLeftForRequest s = sectionFormat s `List.elem` [TramajDoc, TramajJson]

-- | The sections that make the body of a page.
isContent :: Section a -> Bool
isContent s = isMainContent s || isCallout s || isFaq s || isPricing s

-- | Whether the body of an article can only be rendered per request.
hasContentLeftForRequest :: Article [Text] -> Bool
hasContentLeftForRequest (Site.Article _ secs) =
    List.any (\s -> isContent s && isLeftForRequest s) secs

{- | Whether a page can only be rendered per request (see
"KitchenSink.Engine.Dynamic"), hence has no static address: it has the
'DynamicPage' layout, or its own layout needs a section that was left for
request time. A page with a @route@ whose layout needs no such section is an
ordinary page.
-}
isRequestTimeOnly :: Article [Text] -> Bool
isRequestTimeOnly art@(Site.Article _ secs) =
    layoutName == DynamicPage
        || List.any isLeftForRequest inHeaders
        || (rendersContent && hasContentLeftForRequest art)
  where
    layoutName = layoutNameFor art
    -- only the first section of these types is read
    inHeaders =
        List.concatMap (\f -> List.take 1 (List.filter f secs))
            $ [isPreamble, isSocial, isTopic]
            <> [isGlossary | rendersGlossary]
    -- the topics, hashtags and glossary listings show the site, not the body
    -- of the page that declares them
    rendersContent = not (isSpecialLayout layoutName)
    rendersGlossary = case layoutName of
        PublishedArticle -> True
        DocumentationPage -> True
        UnknownLayout _ -> True
        ErrorLayout _ -> True
        _ -> False

-- | TODO: find a proper name for the user-input layout-type that we find in the BuildInfo section.
effectiveLayout :: PublicationStatus -> Text -> ArticleLayout
effectiveLayout Public "article" = PublishedArticle
effectiveLayout Public "chromeless-article" = ChromelessArticle
effectiveLayout Public "index" = IndexPage
effectiveLayout Public "topics" = TopicListingTemplate
effectiveLayout Public "hashtags" = HashTagListingTemplate
effectiveLayout Public "glossary" = GlossaryPage
effectiveLayout Public "application" = SinglePageApp
effectiveLayout Public "gallery" = ImageGallery
effectiveLayout Public "listing" = VariousListing
effectiveLayout Public "documentation" = DocumentationPage
effectiveLayout Public "corporate" = CorporatePage
effectiveLayout Public "dynamic" = DynamicPage
effectiveLayout Public "not-found" = NotFoundPage
effectiveLayout Public t = UnknownLayout t
effectiveLayout Upcoming "article" = UpcomingArticle
effectiveLayout Upcoming "chromeless-article" = ChromelessArticle
effectiveLayout Upcoming "application" = SinglePageApp
effectiveLayout Upcoming "gallery" = ImageGallery
effectiveLayout Upcoming "listing" = VariousListing
effectiveLayout Upcoming "documentation" = DocumentationPage
effectiveLayout Upcoming "corporate" = CorporatePage
effectiveLayout Upcoming t = UnknownLayout t
effectiveLayout Archived "article" = ArchivedArticle
effectiveLayout Archived t = UnknownLayout t
