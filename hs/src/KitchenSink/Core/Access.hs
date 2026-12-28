{-# LANGUAGE OverloadedStrings #-}

{- | Who may read an article: the @auth@ key of its @=base:build-info.json@.

This is the one place that key is interpreted. The request side
("KitchenSink.Engine.Dynamic") uses it to ask for a sign-in, and the layout
("KitchenSink.Layout.Blog.Targets") to leave a page that requires one out of
everything the site publishes, so the two cannot disagree. Whatever cannot be
understood counts as 'Required', never as 'Public'.
-}
module KitchenSink.Core.Access (
    AuthPolicy (..),
    parseAuthPolicy,
    articleAuthPolicy,
    requiresSignIn,
    withoutSignInArticles,
) where

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isAlphaNum)
import Data.List qualified as List
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text

import KitchenSink.Core.Build.Site (Article (..), Site (..))
import KitchenSink.Core.Build.Target (Sourced (..))
import KitchenSink.Core.Section (Format (..), Section (..), SectionType (BuildInfo))
import KitchenSink.Prelude

-- | A page's access policy.
data AuthPolicy = Public | Required
    deriving (Show, Eq)

-- | Reads the value of the @auth@ key. Absent means 'Public'; anything but
-- @"public"@ and @"required"@ is an error, since a typo must not publish a
-- page its author meant to protect.
parseAuthPolicy :: Maybe Text -> Either Text AuthPolicy
parseAuthPolicy Nothing = Right Public
parseAuthPolicy (Just "public") = Right Public
parseAuthPolicy (Just "required") = Right Required
parseAuthPolicy (Just other) = Left ("unknown \"auth\" value " <> Text.pack (show other) <> authValues)

authValues :: Text
authValues = " in the build-info section (expected \"public\" or \"required\")"

-- | The policy of a whole article: 'Required' as soon as one of its
-- build-info sections says so. A build-info section that cannot be read but
-- mentions @auth@ is an error.
articleAuthPolicy :: Article ext [Text] -> Either Text AuthPolicy
articleAuthPolicy (Article _ secs) = do
    policies <- traverse sectionPolicy [(fmt, Text.unlines body) | Section BuildInfo fmt body <- secs]
    pure $ if List.elem Required policies then Required else Public
  where
    sectionPolicy :: (Format, Text) -> Either Text AuthPolicy
    sectionPolicy (Json, body) = case Aeson.eitherDecodeStrict (Text.encodeUtf8 body) of
        Right (Aeson.Object obj) -> case KeyMap.lookup "auth" obj of
            Nothing -> Right Public
            Just Aeson.Null -> Right Public
            Just (Aeson.String v) -> parseAuthPolicy (Just v)
            Just _ -> Left ("the \"auth\" value is not a string" <> authValues)
        Right _ -> Right Public
        Left err -> unreadable body (Text.pack err)
    sectionPolicy (_, body) = unreadable body "not a JSON section"

    unreadable :: Text -> Text -> Either Text AuthPolicy
    unreadable body err
        | List.elem "auth" (Text.split (not . isAlphaNum) body) =
            Left ("the build-info section has an \"auth\" key but cannot be read (" <> err <> ")")
        | otherwise = Right Public

-- | Whether an article must not be published: it requires a sign-in, or its
-- policy cannot be read.
requiresSignIn :: Article ext [Text] -> Bool
requiresSignIn art = articleAuthPolicy art /= Right Public

-- | The site as anybody may see it.
withoutSignInArticles :: Site ext -> Site ext
withoutSignInArticles site =
    site{articles = [src | src@(Sourced _ art) <- articles site, not (requiresSignIn art)]}
