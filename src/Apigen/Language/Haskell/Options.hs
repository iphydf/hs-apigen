{-# LANGUAGE OverloadedStrings #-}
-- | @Network.Tox.C.Options@: the C options object as a Haskell record.
module Apigen.Language.Haskell.Options
    ( optionsModule
    ) where

import qualified Apigen.Knowledge              as K
import           Apigen.Language.Haskell.AST
import           Apigen.Language.Haskell.Model
import           Apigen.Language.Haskell.Names (typeName, valueName)
import           Apigen.Language.Haskell.Safe  (safeType)
import           Apigen.Semantic
import           Data.List                     (find)
import           Data.Maybe                    (mapMaybe)
import           Data.Text                     (Text)

data Option = Option
    { optField  :: Text
    , optCName  :: Text
    , optType   :: SType
    , optGetter :: Text
    , optSetter :: Text
    , optSize   :: Maybe Text
    }

optionsModule :: (Text -> Maybe Text) -> SemanticModel -> Maybe ([Decl], [Export])
optionsModule memberDoc model = do
    res <- K.rootSettings model
    new <- methodName <$> find ((== Constructor) . methodRole) (methods res)
    free <- methodName <$> find ((== Destructor) . methodRole) (methods res)
    errType <- methodErrorType =<< find ((== Constructor) . methodRole) (methods res)
    rootName <- handleName <$> find isRoot (resources model)
    let options = mapMaybe (option res) (properties res)
        -- Disable owned data so C borrows the scoped buffers without copying.
        -- The string and byte setters below ignore the bool return.
        unowned = [ setFlag setter "False"
                  | p <- K.alwaysOnOptions model, Just setter <- [cName' res =<< propWrite p] ]
        -- Always enable C locking (see 'K.lockingOptions').
        locking = [ setFlag setter "True"
                  | p <- K.lockingOptions model, Just setter <- [cName' res =<< propWrite p] ]
        setFlag setter val = App (Var ("Raw." <> setter)) [Var "ptr", App (Var "fromBool") [Var val]]
    fields <- mapM field options
    let err = TCon (typeOf errType)
        ptr = TCon (handleName res <> "Ptr")
        either' t = TApp (TCon "IO") [TApp (TCon "Either") [err, t]]
        raw n = Var ("Raw." <> n)
    return
        ( [ RecordDecl (Just ("Options for a new " <> rootName <> " instance.")) "Options" fields ["Eq", "Read", "Show"]
          , Signature (Just "Default options returned by C for a new instance.") "defaultOptions" (either' (TCon "Options"))
          , Binding "defaultOptions" []
                (App (Var "withNew") [raw new, raw free, Var "peekOptions"])
          , Signature (Just "Run an action with C options set to these values.") "withOptions"
                (TFun [TCon "Options", TFun [ptr] (TApp (TCon "IO") [TCon "a"])] (either' (TCon "a")))
          , Binding "withOptions" [PVar "options", PVar "action"] $
                With ((App (Var "withNew") [raw new, raw free], [PVar "ptr"]) : mapMaybe withScope options)
                    (Do (map Run (unowned ++ locking) ++ map (Run . set) options ++ [Run (App (Var "action") [Var "ptr"])]))
          , Signature (Just "Read the values of a C options object.") "peekOptions" (TFun [ptr] (TApp (TCon "IO") [TCon "Options"]))
          , Binding "peekOptions" [PVar "ptr"] (applicative (Var "Options") (map get options))
          ]
        , [ExportAll "Options", ExportVar "defaultOptions", ExportVar "withOptions", ExportVar "peekOptions"]
        )
  where
    typeOf e = maybe (typeName e) (typeName . enumSemanticName) (findEnum model e)

    option res p
        -- The safe API prevents C from owning memory (see 'withOptions').
        | p `elem` K.alwaysOnOptions model = Nothing
        | p `elem` K.lockingOptions model = Nothing
        | otherwise = case propType p of
            SCallback _    -> Nothing
            SHandle "void" -> Nothing
            ty -> do
                getter <- cName' res =<< propRead p
                setter <- cName' res =<< propWrite p
                return Option
                    { optField  = valueName (propName p)
                    , optCName  = propName p
                    , optType   = ty
                    , optGetter = getter
                    , optSetter = setter
                    , optSize   = cName' res =<< propSize p
                    }

    cName' res name = cFunctionName . mappingOf model res <$> find ((== name) . methodName) (methods res)

    field o = do
        ty <- safeType model (optType o)
        return (Field (optField o) ty (doc o))

    -- Struct member doc (@savedata@ maps to @savedata_data@).
    doc o = case memberDoc (optCName o) of
        Just d  -> Just d
        Nothing -> memberDoc (optCName o <> "_data")

    value o = App (Var (optField o)) [Var "options"]
    ptrName o = valueName (optCName o) <> "Ptr"
    lenName o = valueName (optCName o) <> "Len"

    -- Strings and bytes read by C from pointers that must outlive the setters.
    withScope o = case optType o of
        SString -> Just (App (Var "withCString") [value o], [PVar (ptrName o)])
        SBytes  -> Just (App (Var "withBytesLen") [value o], [PVar (ptrName o), PVar (lenName o)])
        _       -> Nothing

    set o = case optType o of
        SBool   -> call [App (Var "fromBool") [value o]]
        SEnum _ -> call [App (Var "toCEnum") [value o]]
        SScalar _ _ -> call [App (Var "coerce") [value o]]
        SString -> App (Var "void") [call [Var (ptrName o)]]
        SBytes  -> App (Var "void") [call [Var (ptrName o), Var (lenName o)]]
        _       -> call [value o]
      where
        call args = App (Var ("Raw." <> optSetter o)) (Var "ptr" : args)

    get o = case optType o of
        SBool   -> Op (Var "toBool") "<$>" getCall
        SEnum _ -> Op (Var "fromCEnum") "<$>" getCall
        SScalar u _ -> Op (Var (unitNewtype u)) "<$>" getCall
        SString -> Op getCall ">>=" (Var "peekNullableString")
        SBytes  -> case optSize o of
            Just size -> App (Var "peekSizedBytes") [getCall, App (Var ("Raw." <> size)) [Var "ptr"]]
            Nothing   -> getCall
        _       -> getCall
      where
        getCall = callRaw model (optGetter o) [Var "ptr"]

applicative :: Expr -> [Expr] -> Expr
applicative f []       = App (Var "pure") [f]
applicative f (a : as) = foldl (\acc x -> Op acc "<*>" x) (Op f "<$>" a) as
