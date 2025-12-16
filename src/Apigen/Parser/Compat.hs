{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Bind legacy forms of C functions with changed signatures when still
-- declared in headers.
--
-- Such headers declare the new form under the plain name and dispatch via a
-- macro by argument count. Because bindings call the plain C symbol directly,
-- we need the legacy declaration from the `//!TOKSTYLE-` block that Cimple
-- skips.
module Apigen.Parser.Compat (useCompatForms) where

import           Data.Fix           (Fix (..), foldFix)
import qualified Data.Map.Strict    as Map
import           Data.Text          (Text)
import qualified Data.Text          as Text
import           Language.Cimple    (CommentStyle (..), Lexeme (..), Node,
                                     NodeF (..), lexemeText)
import           Language.Cimple.IO (parseText)

type TranslationUnit = (FilePath, [Node (Lexeme Text)])

-- | Replace each function prototype that a `//!TOKSTYLE-` region declares
-- again with that declaration. Functions only declared there stay out.
useCompatForms :: [TranslationUnit] -> [TranslationUnit]
useCompatForms tus = map (fmap (map (foldFix replace))) tus
  where
    forms = Map.fromList
        [ (nameOf proto, proto)
        | proto <- concatMap (concatMap prototypes . regions . snd) tus
        ]
    replace (FunctionDecl scope proto)
        | Just form <- Map.lookup (nameOf proto) forms = Fix (FunctionDecl scope form)
    replace n = Fix n

-- | Get the text of every `//!TOKSTYLE-` region.
regions :: [Node (Lexeme Text)] -> [Text]
regions = concatMap (foldFix go)
  where
    go (Comment Ignore _ body _) = [Text.concat (map lexemeText body)]
    go n                         = concat n

-- | Parse the prototypes in a region's text.
--
-- A region also holds macros, typedefs and preprocessor lines, which may not
-- parse. We parse each statement alone and skip the ones that fail.
prototypes :: Text -> [Node (Lexeme Text)]
prototypes text =
    [ proto
    | stmt <- Text.splitOn ";" text
    , Right [Fix (FunctionDecl _ proto)] <- [parseText (declarationIn stmt <> ";")]
    ]

-- | Drop the preprocessor lines, comments and braces before a statement.
declarationIn :: Text -> Text
declarationIn = Text.unlines . filter code . Text.lines . dropComments
  where
    code l = not (any (`Text.isPrefixOf` Text.strip l) ["#", "extern", "}"])
    dropComments t = case Text.breakOn "/*" t of
        (before, "") -> before
        (before, rest) -> before <> dropComments (Text.drop 2 (snd (Text.breakOn "*/" rest)))

nameOf :: Node (Lexeme Text) -> Text
nameOf (Fix (FunctionPrototype _ name _)) = lexemeText name
nameOf _                                  = ""
