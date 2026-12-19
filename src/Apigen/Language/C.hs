{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
module Apigen.Language.C (generate, generateModules) where

import qualified Apigen.Inference       as I
import           Apigen.Semantic        (CArgSource (..), CFunctionMapping (..),
                                         SCallbackTypeModel (..),
                                         SConstantModel (..), SEnumModel (..),
                                         SEvent (..), SIdTypeModel (..),
                                         SMethod (..), SParameter (..),
                                         SProperty (..), SResource (..),
                                         SScalarTypeModel (..), SType (..),
                                         SemanticModel (..))
import qualified Apigen.Semantic        as S
import           Apigen.SizeExpr        (renderSizeExpr)
import qualified Apigen.Types           as T
import           Data.Fix               (Fix (..))
import qualified Data.List              as List
import           Data.Maybe             (fromMaybe)
import           Data.Text              (Text)
import qualified Data.Text              as Text
import           Language.Cimple        (CommentStyle (..), Lexeme (..),
                                         LexemeClass (..), LiteralType (..),
                                         Node, NodeF (..), Nullability (..),
                                         Scope (..))
import qualified Language.Cimple        as Cimple
import qualified Language.Cimple.Pretty as Pretty

l :: LexemeClass -> Text -> Lexeme Text
l = L (Cimple.AlexPn 0 0 0)

generate :: SemanticModel -> Text
generate model = Pretty.render $ Pretty.plain $ Pretty.ppTranslationUnit $ generateAST model

renderUnit :: Text -> [Node (Lexeme Text)] -> Text
renderUnit guard body = Pretty.render $ Pretty.plain $ Pretty.ppTranslationUnit
    [ Fix $ Comment Regular (l CmtStart "/*") [l CmtWord " Auto-generated API headers "] (l CmtEnd "*/")
    , Fix $ PreprocIfndef (l IdVar guard)
        [ Fix $ Group $
          [ Fix $ PreprocDefine (l IdVar guard)
          , Fix $ PreprocInclude (l LitString "<stdint.h>")
          , Fix $ PreprocInclude (l LitString "<stdbool.h>")
          , Fix $ PreprocInclude (l LitString "<stddef.h>")
          ]
          ++ body
        ]
        (Fix $ Group [])
    ]

-- | Emit a translation unit per source header plus a prelude for array
-- typedefs. Re-parsing then finds every declaration in the right header.
generateModules :: SemanticModel -> [(FilePath, Text)]
generateModules (SemanticModel enums_ constants_ idTypes_ scalarTypes_ callbacks_ resources_ _variants arrayTypes_ cp _ _ _ _) =
    let allRes = resources_
        apiName = Text.toUpper cp
        arrayTypedefs = [ generateArrayTypedef (cp <> "_" <> semName) sizeConst
                        | (sizeConst, semName) <- arrayTypes_ ]
        names = CNames idTypes_ scalarTypes_
        preludeBody = arrayTypedefs
        prelude = ("__prelude.h", renderUnit (apiName <> "_API_PRELUDE_H") preludeBody)

        -- Preserve input file order (matching the root method order).
        roots = filter S.isRoot resources_
        files = List.nub $ concat [ map methodFile (methods r) ++ [resourceFile r] | r <- roots ++ resources_ ]
            ++ map enumFile enums_ ++ map cbFile callbacks_ ++ map scalarFile scalarTypes_
            ++ map constantFile constants_
        unit fileName =
            -- Forward-declare borrowed handles in headers that define resources (like
            -- Tox in tox_options.h). Headers with no resources default to the root
            -- handle.
            let own = [ r | r <- resources_, resourceFile r == fileName ]
                borrowed = [ r | r <- resources_, resourceFile r /= fileName
                               , any ((== fileName) . methodFile) (methods r) ]
                rs = own ++ if null own then [] else borrowed
                fwd = [ Fix $ Typedef (Fix $ TyStruct (l IdSueType (S.cName r))) (l IdSueType (S.cName r)) []
                      | r <- rs, case resourceType r of S.ResHandle -> True; _ -> False ]
                body = map generateConstant [ c | c <- constants_, constantFile c == fileName ]
                    ++ map (generateScalarTypedef names) [ u | u <- scalarTypes_, scalarFile u == fileName ]
                    ++ map generateEnum [ e | e <- enums_, enumFile e == fileName ]
                    ++ map (generateCallbackTypedef names allRes) [ c | c <- callbacks_, cbFile c == fileName ]
                    ++ fwd
                    ++ concatMap (generateResourceIn names allRes fileName) resources_
                guard = apiName <> "_API_" <> sanitizeGuard fileName <> "_H"
            in (Text.unpack fileName, renderUnit guard body)
    in prelude : map unit files
  where
    sanitizeGuard = Text.toUpper . Text.map (\c -> if c `elem` ("./- " :: String) then '_' else c)

generateAST :: SemanticModel -> [Node (Lexeme Text)]
generateAST (SemanticModel enums_ constants_ idTypes_ scalarTypes_ callbacks_ resources_ _variants arrayTypes_ cp _ _ _ _) =
    let allRes = resources_
        apiName = Text.toUpper cp
        headerGuard = apiName <> "_API_H"
        handleForwardDecls = [ Fix $ Typedef (Fix $ TyStruct (l IdSueType (S.cName r))) (l IdSueType (S.cName r)) []
                             | r <- allRes, case resourceType r of S.ResHandle -> True; _ -> False ]
        names = CNames idTypes_ scalarTypes_
        -- For the round-trip.
        arrayTypedefs = [ generateArrayTypedef (cp <> "_" <> semName) sizeConst
                        | (sizeConst, semName) <- arrayTypes_ ]
    in [ Fix $ Comment Regular (l CmtStart "/*") [l CmtWord " Auto-generated API headers "] (l CmtEnd "*/")
    , Fix $ PreprocIfndef (l IdVar headerGuard)
        [ Fix $ Group $
          [ Fix $ PreprocDefine (l IdVar headerGuard)
          , Fix $ PreprocInclude (l LitString "<stdint.h>")
          , Fix $ PreprocInclude (l LitString "<stdbool.h>")
          , Fix $ PreprocInclude (l LitString "<stddef.h>")
          ]
          ++ map generateConstant constants_
          ++ map generateEnum enums_
          ++ handleForwardDecls
          ++ arrayTypedefs
          ++ map (generateScalarTypedef names) scalarTypes_
          ++ map (generateCallbackTypedef names allRes) callbacks_
          ++ concatMap (generateResource names allRes) resources_
        ]
        (Fix $ Group [])
    ]

-- | @typedef uint8_t <name>[<sizeConst>];@
generateArrayTypedef :: Text -> Text -> Node (Lexeme Text)
generateArrayTypedef name sizeConst =
    Fix $ Typedef (Fix $ TyStd (l IdStdType "uint8_t")) (l IdSueType name)
        [ Fix $ DeclSpecArray NullabilityUnspecified (Just (Fix $ VarExpr (l IdVar sizeConst))) ]

-- | C typedef lookup for model IDs and scalar units.
data CNames = CNames
    { cnIds     :: [SIdTypeModel]
    , cnScalars :: [SScalarTypeModel]
    }

-- | @typedef uint32_t Toxav_Bit_Rate;@
generateScalarTypedef :: CNames -> SScalarTypeModel -> Node (Lexeme Text)
generateScalarTypedef names m =
    Fix $ Typedef (toCType names [] (scalarType m)) (l IdSueType (scalarCName m)) []

generateConstant :: SConstantModel -> Node (Lexeme Text)
generateConstant (SConstantModel name val _) =
    Fix $ PreprocDefineConst (l IdVar name) (Fix $ LiteralExpr Int (l LitInteger (Text.pack (show val))))

generateCallbackTypedef :: CNames -> [SResource] -> S.SCallbackTypeModel -> Node (Lexeme Text)
generateCallbackTypedef ids allRes (S.SCallbackTypeModel _ cNm params _) =
    let pNodes = concatMap paramNodes params
        paramNodes p = generateParamDecl ids allRes p
            : [ Fix $ VarDecl (toCType ids allRes len) (l IdVar (paramName p <> "_length")) [] | Just len <- [paramLength p] ]
    in Fix $ TypedefFunction $ Fix $ FunctionPrototype (Fix $ TyStd (l KwVoid "void")) (l IdFuncType cNm) pNodes



generateEnum :: SEnumModel -> Node (Lexeme Text)
generateEnum (SEnumModel name _ members _ _) =
    -- Always write explicit values, otherwise bit flags (like
    -- @Toxav_Friend_Call_State@) would be parsed back as 0, 1, 2.
    Fix $ EnumDecl (l IdSueType name)
                   [ Fix $ Enumerator (l IdConst (S.enumMemberCName m))
                       (Just (Fix $ LiteralExpr Int (l LitInteger (Text.pack (show (S.enumMemberValue m))))))
                   | m <- members
                   ]
                   (l IdSueType name)

generateResource :: CNames -> [SResource] -> SResource -> [Node (Lexeme Text)]
generateResource ids allRes res =
    let idTypedef = case resourceType res of
            S.ResId (S.SResourceId idNm) ->
                 let cNm = case List.find ((== idNm) . S.idName) (cnIds ids) of
                                Just m  -> S.idCName m
                                Nothing -> idNm
                 in [ Fix $ Typedef (Fix $ TyStd (l IdStdType "uint32_t")) (l IdSueType cNm) [] ]
            _ -> []
        props = concatMap (generateProperty ids allRes res) (properties res)
        meths = map (generateMethod ids allRes res) (methods res)
        evs = map (generateEvent ids allRes res) (events res)
    in idTypedef ++ props ++ meths ++ evs

-- | Emit a resource in a single header: full declarations in the home header,
-- or only local methods elsewhere.
generateResourceIn :: CNames -> [SResource] -> Text -> SResource -> [Node (Lexeme Text)]
generateResourceIn ids allRes fileName res
    | resourceFile res == fileName =
        generateResource ids allRes res { methods = filter ((== fileName) . methodFile) (methods res) }
    | otherwise =
        map (generateMethod ids allRes res) (filter ((== fileName) . methodFile) (methods res))

generateProperty :: CNames -> [SResource] -> SResource -> SProperty -> [Node (Lexeme Text)]
generateProperty _ _ _ _ = []

generateMethod :: CNames -> [SResource] -> SResource -> SMethod -> Node (Lexeme Text)
generateMethod ids allRes res meth =
    let cmap = case methodMapping meth of
            S.CustomMapping c -> c
            S.StandardMapping -> I.inferCFunctionMapping allRes res meth
    in generateCFunction ids allRes res cmap (inferReturnType cmap (output meth)) (Just (output meth)) (methodReturnNullable meth) (methodReturnConst meth)

generateEvent :: CNames -> [SResource] -> SResource -> SEvent -> Node (Lexeme Text)
generateEvent ids allRes res ev =
    let args = [S.ThisObject T.MutableThis, S.SemanticArg 0] ++ [S.UserData | eventHasUserData ev]
        cmap = S.CFunctionMapping (eventRegistrar ev) args Nothing Nothing Nothing [SParameter "callback" (SCallback (cCallback ev)) T.MutableThis [] True Nothing] SVoid []
    in generateCFunction ids allRes res cmap SVoid Nothing False False

generateCFunction :: CNames -> [SResource] -> SResource -> CFunctionMapping -> SType -> Maybe SType -> Bool -> Bool -> Node (Lexeme Text)
generateCFunction ids allRes res (CFunctionMapping name args _ _ mErr semParams cRet argNames) _ bufferType retNull retConst =
    let retNode = constPointee (toCType ids allRes cRet)
        -- For the round-trip.
        retNode' = if retNull then Fix (TyNullable retNode) else retNode
        constPointee node = case node of
            Fix (TyPointer pointee) | retConst -> Fix (TyPointer (Fix (TyConst pointee)))
            _                                  -> node
    in Fix $ FunctionDecl Global $ Fix $ FunctionPrototype retNode' (l IdFuncType name) (generateArgs ids allRes res mErr args semParams bufferType argNames)

generateArgs :: CNames -> [SResource] -> SResource -> Maybe Text -> [CArgSource] -> [SParameter] -> Maybe SType -> [Text] -> [Node (Lexeme Text)]
generateArgs ids allRes res mErr args semParams bufferType argNames =
    if null args
    then [ Fix $ TyStd (l KwVoid "void") ]
    else map (generateArg ids allRes res mErr semParams bufferType argNames) (zip [0..] args)

generateArg :: CNames -> [SResource] -> SResource -> Maybe Text -> [SParameter] -> Maybe SType -> [Text] -> (Int, CArgSource) -> Node (Lexeme Text)
generateArg ids allRes res mErr semParams bufferType argNames (i, src) =
    let pName = case drop i argNames of
            n : _ -> n
            []    -> inferParamName ids allRes res src semParams i
    in case src of
        ThisObject cns ->
            Fix $ VarDecl (identityTypeFor ids allRes (resourceName res) cns) (l IdVar pName) []
        PathObject n cns ->
            let tyName = I.resolvePathTarget allRes res n
            in Fix $ VarDecl (identityTypeFor ids allRes tyName cns) (l IdVar pName) []
        PathId n ->
            let tyName = I.resolvePathTarget allRes res n
            in Fix $ VarDecl (identityTypeFor ids allRes tyName T.MutableThis) (l IdVar pName) []
        SemanticArg n ->
            if n < length semParams then
                let p = semParams !! n
                    ty = paramType p
                    cns = paramConstness p
                    nullability = if paramNullable p then Nullable else NullabilityUnspecified
                in case ty of
                    SFixedBytes sizer _ ->
                        let base = toCType ids allRes ty
                            cns' = if cns == T.ConstThis then Fix (TyConst base) else base
                            dim = Fix $ VarExpr (l IdVar (renderSizeExpr sizer))
                        in Fix $ VarDecl cns' (l IdVar pName) [Fix $ DeclSpecArray nullability (Just dim)]
                    SFixedList t sizer _ ->
                        let base = toCType ids allRes t
                            cns' = if cns == T.ConstThis then Fix (TyConst base) else base
                            dim = Fix $ VarExpr (l IdVar (renderSizeExpr sizer))
                        in Fix $ VarDecl cns' (l IdVar pName) [Fix $ DeclSpecArray nullability (Just dim)]
                    _ ->
                        let base = toCType ids allRes ty
                            final = if cns == T.ConstThis
                                    then case base of
                                        Fix (TyPointer t) -> Fix (TyPointer (Fix (TyConst t)))
                                        _                 -> Fix (TyConst base)
                                    else base
                            final' = if paramNullable p then Fix (TyNullable final) else final
                        in Fix $ VarDecl final' (l IdVar pName) []
            else Fix $ VarDecl (Fix $ TyPointer (Fix $ TyStd (l KwVoid "void"))) (l IdVar pName) []
        ErrorPtr ->
            let errTy = fromMaybe "void" mErr
            in Fix $ VarDecl (Fix $ TyPointer (Fix $ TyUserDefined (l IdSueType errTy))) (l IdVar pName) []
        BufferPtr mSizer ->
            let base = case bufferType of
                    Just (SList t) -> toCType ids allRes t
                    Just (SFixedList t _ _) -> toCType ids allRes t
                    _ -> Fix $ TyStd (l IdStdType "uint8_t")
            in case mSizer of
                Just sizer ->
                    let dim = Fix $ VarExpr (l IdVar (renderSizeExpr sizer))
                    in Fix $ VarDecl base (l IdVar pName) [Fix $ DeclSpecArray NullabilityUnspecified (Just dim)]
                Nothing    -> Fix $ VarDecl (Fix $ TyPointer base) (l IdVar pName) []
        BufferSize t -> Fix $ VarDecl (toCType ids allRes t) (l IdVar pName) []
        UserData -> Fix $ VarDecl (Fix $ TyPointer (Fix $ TyStd (l KwVoid "void"))) (l IdVar pName) []
        Constant v ->
            let var = Fix $ VarDecl (Fix $ TyStd (l IdStdType "int")) (l IdVar pName) []
                comment = Fix $ Comment Regular (l CmtStart "/*") [l CmtWord (Text.pack (show v))] (l CmtEnd "*/")
            in Fix $ Commented comment var

identityTypeFor :: CNames -> [SResource] -> Text -> T.Constness -> Node (Lexeme Text)
identityTypeFor ids allRes name cns =
    let numName = name <> "_Number"
        idNm = name <> "_Id"
        findIdCName sName = fmap S.idCName $ List.find ((== sName) . S.idName) (cnIds ids)
        findResCName sName = fmap S.cName $ List.find ((== sName) . S.resourceName) allRes
    in case findIdCName name of
        Just cNm -> Fix $ TyUserDefined (l IdSueType cNm)
        Nothing -> case findIdCName numName of
            Just cNm -> Fix $ TyUserDefined (l IdSueType cNm)
            Nothing -> case findIdCName idNm of
                Just cNm -> Fix $ TyUserDefined (l IdSueType cNm)
                Nothing ->
                    let cNm = fromMaybe name (findResCName name)
                        base = Fix $ TyUserDefined (l IdSueType cNm)
                        base' = if cns == T.ConstThis then Fix (TyConst base) else base
                    in Fix $ TyPointer base'

inferReturnType :: CFunctionMapping -> SType -> SType
inferReturnType cmap semRet =
    if any isBufferPtr (argMapping cmap)
    then SBool
    else semRet
  where
    isBufferPtr (BufferPtr _) = True
    isBufferPtr _             = False

inferParamName :: CNames -> [SResource] -> SResource -> CArgSource -> [SParameter] -> Int -> Text
inferParamName ids allRes res src semParams i =
    case src of
        ThisObject _    -> I.deriveHandleName allRes "" (resourceName res)
        PathObject n _  ->
            let tyName = I.resolvePathTarget allRes res n
            in I.deriveHandleName allRes "" tyName
        PathId n ->
            let tyName = I.resolvePathTarget allRes res n
                suffix = if any (\m -> S.idName m == tyName <> "_Number") (cnIds ids) then "_number" else "_id"
            in I.deriveHandleName allRes "" (tyName <> suffix)
        SemanticArg n   -> if n < length semParams then paramName (semParams !! n) else "err"
        ErrorPtr        -> "error"
        BufferPtr _     -> "data" -- generateProperty renames it
        BufferSize _    -> "length"
        UserData        -> "user_data"
        Constant _      -> "const_" <> Text.pack (show i)


toCType :: CNames -> [SResource] -> SType -> Node (Lexeme Text)
toCType ids allRes = \case
    SVoid -> Fix $ TyStd (l KwVoid "void")
    SBool -> Fix $ TyStd (l IdStdType "bool")
    SInt 8 -> Fix $ TyStd (l IdStdType "int8_t")
    SInt 16 -> Fix $ TyStd (l IdStdType "int16_t")
    SInt 32 -> Fix $ TyStd (l IdStdType "int32_t")
    SInt 64 -> Fix $ TyStd (l IdStdType "int64_t")
    SUInt 8 -> Fix $ TyStd (l IdStdType "uint8_t")
    SUInt 16 -> Fix $ TyStd (l IdStdType "uint16_t")
    SUInt 32 -> Fix $ TyStd (l IdStdType "uint32_t")
    SUInt 64 -> Fix $ TyStd (l IdStdType "uint64_t")
    SSizeT -> Fix $ TyStd (l IdStdType "size_t")
    SString -> Fix $ TyPointer (Fix $ TyStd (l IdStdType "char"))
    SBytes -> Fix $ TyPointer (Fix $ TyStd (l IdStdType "uint8_t"))
    SFixedBytes _ _ -> Fix $ TyStd (l IdStdType "uint8_t")
    SFixedList t _ _ -> toCType ids allRes t
    SEnum n -> Fix $ TyUserDefined (l IdSueType n)
    SHandle n ->
        let cNm = case List.find ((== n) . S.resourceName) allRes of
                      Just r  -> S.cName r
                      Nothing -> n
        in Fix $ TyPointer (Fix $ TyUserDefined (l IdSueType cNm))
    SResourceId n ->
        let cNm = case List.find ((== n) . S.idName) (cnIds ids) of
                      Just m  -> S.idCName m
                      Nothing -> n
        in Fix $ TyUserDefined (l IdSueType cNm)
    SScalar n t -> case List.find ((== n) . S.scalarName) (cnScalars ids) of
        Just m  -> Fix $ TyUserDefined (l IdSueType (S.scalarCName m))
        Nothing -> toCType ids allRes t
    SList (SUInt 8) -> Fix $ TyPointer (Fix $ TyStd (l IdStdType "uint8_t"))
    SList t -> Fix $ TyPointer (toCType ids allRes t)
    SCallback n -> Fix $ TyPointer (Fix $ TyUserDefined (l IdSueType n))
    _ -> Fix $ TyPointer (Fix $ TyStd (l KwVoid "void"))

generateParamDecl :: CNames -> [SResource] -> SParameter -> Node (Lexeme Text)
generateParamDecl ids allRes SParameter { paramName = n, paramType = t, paramConstness = cns } =
    case t of
        SFixedBytes sizer _ ->
             let base = toCType ids allRes t
                 base' = if cns == T.ConstThis then Fix (TyConst base) else base
                 dim = Fix $ VarExpr (l IdVar (renderSizeExpr sizer))
             in Fix $ VarDecl base' (l IdVar n) [Fix $ DeclSpecArray NullabilityUnspecified (Just dim)]
        SFixedList t' sizer _ ->
             let base' = toCType ids allRes t'
                 base'' = if cns == T.ConstThis then Fix (TyConst base') else base'
                 dim = Fix $ VarExpr (l IdVar (renderSizeExpr sizer))
             in Fix $ VarDecl base'' (l IdVar n) [Fix $ DeclSpecArray NullabilityUnspecified (Just dim)]
        _ ->
            let base = toCType ids allRes t
                base' = if cns == T.ConstThis
                        then case base of
                            Fix (TyPointer p) -> Fix (TyPointer (Fix (TyConst p)))
                            _                 -> Fix (TyConst base)
                        else base
            in Fix $ VarDecl base' (l IdVar n) []
