{-# LANGUAGE OverloadedStrings #-}
-- | Options for the root constructor. Any undefined option uses the C default.
module Apigen.Language.Js.Options
    ( Option (..)
    , options
    ) where

import qualified Apigen.Knowledge             as K
import           Apigen.Language.Js.Functions
import           Apigen.Language.Js.Names
import           Apigen.Model                 (cFunctionOf)
import           Apigen.Namespace             (nameWords)
import           Apigen.Semantic
import           Data.List                    (find, stripPrefix)
import           Data.Maybe                   (fromMaybe)
import           Data.Text                    (Text)
import qualified Data.Text                    as Text

data Option = Option
    { optionName   :: Text
    , optionType   :: Text        -- ^ TypeScript type.
    , optionNative :: Maybe Text  -- ^ C++ table entry. We write code for callbacks by hand.
    }

-- | User-settable options for the root constructor. We skip locking options
-- because JavaScript is single-threaded, and C doesn't need to copy values that
-- are only used during the constructor call.
options :: SemanticModel -> [Option]
options model =
    [ option s p setter given
    | Just s <- [K.rootSettings model]
    , p <- properties s, p `notElem` (K.alwaysOnOptions model ++ K.lockingOptions model), propType p /= SHandle "void"
    , Just setter <- [propWrite p >>= \n -> find ((== n) . methodName) (methods s)]
    , given : _ <- [inputs setter] ]
  where
    option s p setter given = case propType p of
        SCallback cb -> Option name (callbackType cb) Nothing
        _            -> Option name (tsType v) (Just ("option<" <> commaSep ([quote name, cFunctionOf setter] ++ special) <> ">"))
      where
        -- Take the name from the setter (@savedataData@ for @savedata_data@).
        setterWords = nameWords (cFunctionOf setter)
        name = camel (fromMaybe setterWords (stripPrefix (nameWords (cPrefix s) ++ ["set"]) setterWords))
        v = value model (paramType given)
        special = [ cppType v | paramType given `elem` [SBytes, SString] ]
    -- All callbacks have an instance and user data in C.
    callbackType n = case find (\c -> cbName c == n || cbCName c == n) (callbacks model) of
        Just cb -> "(" <> commaSep [ camel (nameWords (paramName p)) <> ": " <> tsType (value model (paramType p)) | p <- cbParams cb, not (passedToAll (paramType p)) ] <> ") => void"
        Nothing -> error ("JavaScript: no callback " <> Text.unpack n)
    passedToAll (SHandle h) = h == "void" || h `elem` [ resourceName r | r <- resources model, isRoot r ]
    passedToAll _           = False
