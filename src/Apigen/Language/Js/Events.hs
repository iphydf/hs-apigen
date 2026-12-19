{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Event descriptors for the root and other instances. Root events come from
-- the C event list, while other instances only have callbacks so we buffer
-- their events until the next iteration.
module Apigen.Language.Js.Events
    ( Event (..)
    , Property (..)
    , instanceEvents
    ) where

import           Apigen.Handles
import qualified Apigen.Knowledge             as K
import           Apigen.Language.Js.Functions
import           Apigen.Language.Js.Names
import           Apigen.Model                 (cFunctionOf, derivedCounts,
                                               derivedName, findEnum,
                                               sizeOfType)
import           Apigen.Namespace             (nameWords)
import           Apigen.Semantic
import           Apigen.SizeExpr              (SizeExpr (..), renderSizeExpr)
import           Data.List                    (find)
import           Data.Maybe                   (fromMaybe, maybeToList)
import           Data.Text                    (Text)
import qualified Data.Text                    as Text

data Event = Event
    { eventType       :: Text        -- ^ @BAR_NAME@
    , eventGetter     :: Maybe Text  -- ^ @lib_event_get_bar_name@, for recorded events.
    , eventSource     :: SEvent
    , eventProperties :: [Property]
    }

data Property = Property
    { propertyName   :: Text
    , propertyType   :: Text  -- ^ TypeScript type.
    , propertyNative :: Text  -- ^ C++ expression.
    }

instanceEvents :: SemanticModel -> SResource -> [Event]
instanceEvents model r = case K.eventsVariant model of
    Just v | isRoot r ->
        [ Event (memberName m) (Just (memberGetter m)) e (map (recorded model res e) (properties' e))
        | m <- variantMembers v
        , Just e <- [K.rootEvent model (Text.toLower (memberName m))]
        , Just res <- [find ((== memberType m) . resourceName) (resources model)] ]
    _ -> [ Event (Text.toUpper (eventName e)) Nothing e (map (kept model e) (properties' e)) | e <- events r ]
  where
    -- Skip array lengths and strides, because JavaScript arrays already have a
    -- length and we strip padding.
    properties' e = [ p | p <- eventParams e, paramName p `notElem` map derivedName (derivedCounts (eventParams e)), not (isStride e p) ]
    isStride e p = or [ s == paramName p | q <- eventParams e, Just (_, s, _) <- [plane (paramType q)] ]

-- | Property name for an event parameter. Every event already has a @type@
-- field, so if an enum parameter is named @type@ we use the enum's name
-- instead.
nameOf :: SemanticModel -> SParameter -> Text
nameOf model p = case paramType p of
    SResourceId i | Just h <- handleOfId model i -> camel (handleFieldWords model h p)
    SEnum e | paramName p == "type", Just en <- findEnum model e -> camel (nameWords (enumSemanticName en))
    _ -> camel (nameWords (paramName p))

typeOf :: SemanticModel -> SEvent -> SParameter -> Value
typeOf model e p = case paramType p of
    SBytes                                             -> (value model SBytes) { tsType = "Uint8Array" }
    t | Just en <- flagsOf model e p                   -> Value ("ReadonlySet<" <> enumClass en <> ">") ("Flags<" <> enumName en <> ">")
      | Just _ <- sizeOfType t, not (isConstantSize t) -> Value (typedArray (elementType t)) ""
      | otherwise                                      -> value model t
  where
    isConstantSize t = or [ s `elem` map constantName (constants model) | Just (SizeVar s) <- [sizeOfType t] ]

flagsOf :: SemanticModel -> SEvent -> SParameter -> Maybe SEnumModel
flagsOf model e p = do
    en <- findEnum model =<< K.enumParam model (cCallback e, paramName p)
    if enumKind en == FlagsEnum then Just en else Nothing

recorded :: SemanticModel -> SResource -> SEvent -> SParameter -> Property
recorded model res e p = Property (nameOf model p) (tsType t)
    ("Property<" <> commaSep ([quote (nameOf model p), cppType t] ++ getters) <> ">")
  where
    t = typeOf model e p
    getters = [cFunctionOf get] ++ case paramType p of
        SBytes        -> maybeToList (sizeFunctionOf get)
        SResourceId _ -> cFunctionOf <$> maybeToList (K.eventKey model res p)
        _             -> []
    get = fromMaybe (error ("JavaScript: no getter for " <> show (paramName p) <> " in " <> show (resourceName res))) $
        find ((== cPrefix res <> "get_" <> paramName p) . methodName) (methods res)
    sizeFunctionOf m = case methodMapping m of
        CustomMapping cm -> cSizeFunctionName cm
        StandardMapping  -> Nothing

kept :: SemanticModel -> SEvent -> SParameter -> Property
kept model e p = Property (nameOf model p) (tsType t) ("keep<" <> quote (nameOf model p) <> ">(" <> copy <> ")")
  where
    t = typeOf model e p
    n = paramName p
    copy = case paramType p of
        SResourceId i | Just h <- handleOfId model i -> "Found<" <> handleType h <> ">(user_data, " <> n <> ")"
        SBytes -> "copy_array(" <> commaSep [n, n <> "_length"] <> ")"
        ty | Just (w, s, h) <- plane ty -> "copy_plane(" <> commaSep [n, renderSizeExpr w, s, renderSizeExpr h] <> ")"
           | Just size <- sizeOfType ty -> "copy_array(" <> commaSep [n, renderSizeExpr size] <> ")"
           | Just _ <- flagsOf model e p -> cppType t <> "(" <> n <> ")"
           | otherwise -> n

-- | Extract width, stride and height of a video plane from a size expression of
-- the form @max(width, abs(stride)) * height@.
plane :: SType -> Maybe (SizeExpr, Text, SizeExpr)
plane t = case sizeOfType t of
    Just (SizeOp '*' (SizeCall "max" [w, SizeCall "abs" [SizeVar s]]) h) -> Just (w, s, h)
    _                                                                    -> Nothing
