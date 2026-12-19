{-# LANGUAGE OverloadedStrings #-}
-- | Library name prefixes used in C symbols.
--
-- Each C symbol starts with a library prefix cased by kind (@lib_friend_add@,
-- @Lib_Err_Friend_Add@, @LIB_ERR_FRIEND_ADD_OK@). When headers cover multiple
-- libraries, the root library comes first.
module Apigen.Namespace
    ( namespaces
    , rootNamespace
    , splitNamespace
    , namespaceOf
    , stripNamespace
    , errorStem
    , shortNamespace
    , resourceNamespace
    , libraryHandle
    , secondaryHandles
    , nameWords
    ) where

import qualified Apigen.Knowledge as Knowledge
import           Apigen.Semantic
import           Data.List        (find)
import           Data.Text        (Text)
import qualified Data.Text        as Text

-- | Return lowercase library prefixes with root first.
namespaces :: SemanticModel -> [Text]
namespaces = Knowledge.libraryWords

-- | Root library prefix: @lib@ for @lib_new@.
rootNamespace :: SemanticModel -> Text
rootNamespace = Knowledge.rootLibrary

-- | Split a name into a lowercase library prefix and the original-case
-- remainder.
splitNamespace :: [Text] -> Text -> Maybe (Text, Text)
splitNamespace nss name = case Text.breakOn "_" name of
    (w, rest) | Just ns <- find (named (Text.toLower w)) nss, Just bare <- Text.stripPrefix "_" rest, not (Text.null bare)
        -> Just (ns, bare)
    _ -> Nothing
  where
    -- Match short prefixes for secondary libraries (e.g. @Av_Call_Control@ is
    -- in toxav).
    named w ns = w == ns || w == shortNamespace nss ns

namespaceOf :: [Text] -> Text -> Maybe Text
namespaceOf nss = fmap fst . splitNamespace nss

-- | Drop the leading library prefix if present.
stripNamespace :: [Text] -> Text -> Text
stripNamespace nss name = maybe name snd (splitNamespace nss name)

-- | Strip the library prefix and @Err@ (@Lib_Err_Friend_Add@ becomes
-- @Friend_Add@).
errorStem :: [Text] -> Text -> Maybe Text
errorStem nss name = do
    (_, bare) <- splitNamespace nss name
    case Text.breakOn "_" bare of
        (w, rest) | Text.toLower w == "err" -> Text.stripPrefix "_" rest
        _                                   -> Nothing

-- | Strip the root prefix from a library name (e.g. @libav@ becomes @av@ when
-- root is @lib@).
shortNamespace :: [Text] -> Text -> Text
shortNamespace nss ns = case nss of
    root : _ | ns /= root, Just short <- Text.stripPrefix root ns, not (Text.null short) -> short
    _ -> ns

-- | Find the library namespace of a resource from its C prefix.
resourceNamespace :: [Text] -> SResource -> Maybe Text
resourceNamespace nss res = case Text.toLower (fst (Text.breakOn "_" (cPrefix res))) of
    w | w `elem` nss -> Just w
    _                -> Nothing

-- | Find the main handle for a library (functions prefixed like @lib_iterate@).
libraryHandle :: SemanticModel -> Text -> Maybe SResource
libraryHandle model ns = find (\r -> cPrefix r == ns <> "_") (resources model)

-- | Return handles for all non-root libraries.
secondaryHandles :: SemanticModel -> [SResource]
secondaryHandles = Knowledge.libraryHandles

-- | Split a C name into lower-case words: @FRIEND_ADD@ is @friend@ and @add@.
nameWords :: Text -> [Text]
nameWords = filter (not . Text.null) . Text.splitOn "_" . Text.toLower
