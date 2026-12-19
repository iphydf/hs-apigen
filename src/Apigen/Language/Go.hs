{-# LANGUAGE OverloadedStrings #-}
-- | Go bindings (one package per header directory). Generates C API errors,
-- types, options, events, and resource files once all methods for a resource
-- can be generated.
module Apigen.Language.Go
    ( generate
    ) where

import           Apigen.Language.Go.Errors    (errorFiles)
import           Apigen.Language.Go.Events    (callbackEventFiles, eventFiles)
import           Apigen.Language.Go.Options   (optionsFile)
import           Apigen.Language.Go.Package   (packages)
import           Apigen.Language.Go.Resources (resourceFiles)
import           Apigen.Language.Go.Types     (typeFiles)
import           Apigen.Parser.Docs           (Docs)
import           Apigen.Semantic
import           Data.Text                    (Text)

generate :: Docs -> SemanticModel -> [(FilePath, Text)]
generate docs model = errorFiles model ++ typeFiles model ++ resourceFiles docs model
    ++ [ f | p : _ <- [packages model], Just f <- [optionsFile model p] ]
    ++ concat [ eventFiles model p | p : _ <- [packages model] ]
    ++ callbackEventFiles model
