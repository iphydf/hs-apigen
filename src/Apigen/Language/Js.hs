-- | JavaScript bindings. We generate TypeScript classes and C++ tables for a
-- Node-API addon. The base classes and C++ templates are written by hand.
module Apigen.Language.Js
    ( generate
    ) where

import           Apigen.Language.Js.Native     (nativeFiles)
import           Apigen.Language.Js.TypeScript (typeScriptFiles)
import           Apigen.Parser.Docs            (Docs)
import           Apigen.Semantic
import           Data.Text                     (Text)

generate :: Docs -> SemanticModel -> [(FilePath, Text)]
generate docs model = typeScriptFiles docs model ++ nativeFiles docs model
