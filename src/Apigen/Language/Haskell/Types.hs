{-# LANGUAGE OverloadedStrings #-}
-- | @Network.Tox.C.Types@ and @Network.Tox.C.Constants@: types and constants
-- shared by the safe API.
module Apigen.Language.Haskell.Types
    ( typesModule
    , constantsModule
    , typesExports
    , typesConstructors
    , constantNames
    ) where

import qualified Apigen.Knowledge                as K
import           Apigen.Language.Haskell.AST
import           Apigen.Language.Haskell.Imports (baseScope, importsFor,
                                                  scopeOf)
import           Apigen.Language.Haskell.Model
import           Apigen.Language.Haskell.Names   (typeName, valueName)
import           Apigen.Model                    (isOpenEnum)
import           Apigen.Semantic
import           Data.List                       (partition)
import           Data.Text                       (Text)
import qualified Data.Text                       as Text

-- | Lookup functions for doc comments by C name and enum member docs by enum
-- and member name.
type Docs' = (Text -> Maybe Text, Text -> Text -> Maybe Text)

constantNames :: SemanticModel -> [(Text, Text)]
constantNames model = [ (constantName c, valueName (constantName c)) | c <- constants model ]

constantsModule :: (Text -> Maybe Text) -> SemanticModel -> Module
constantsModule doc model = Module
    { modName    = safeModule model "Constants"
    , modDoc     = Just "Numeric constants from the C API."
    , modPragmas = []
    , modExports = Just [ ExportVar n | (_, n) <- constantNames model ]
    , modImports = []
    , modDecls   = concat
        [ [ Signature (doc (constantName c)) n (TCon "Int")
          , Binding n [] (Lit (fromIntegral (constantValue c)))
          ]
        | c <- constants model, let n = valueName (constantName c) ]
    }

typesConstructors :: SemanticModel -> [(Text, Text)]
typesConstructors model =
    [ (conName c, n) | DataDecl _ n cons _ <- typesDecls (const Nothing, \_ _ -> Nothing) model, c <- cons ]

typesExports :: SemanticModel -> [Export]
typesExports = concatMap snd . exportGroups

exportGroups :: SemanticModel -> [(Text, [Export])]
exportGroups model =
    [ ("Enumerations", [ ExportAll (typeName (enumSemanticName e)) | e <- closed ])
    , ("Open enumerations", concat [ ExportAll (typeName (enumSemanticName e))
                                     : [ ExportPattern (typeName (enumSemanticName e) <> typeName (enumMemberName m))
                                       | m <- enumMembers e ]
                                   | e <- open ])
    , ("Numbers", [ ExportAll (typeName (idName i)) | i <- idTypes model ])
    , ("Units", [ ExportAll (unitNewtype (scalarName u)) | u <- scalarTypes model ])
    , ("Fixed-size byte strings", [ ExportVar (typeName name) | (_, name) <- arrayTypes model ])
    , ("Handles", [ ExportAll (handleName r) | r <- safeHandles model ])
    ]
  where
    (open, closed) = partition isOpenEnum (enums model)

typesModule :: Docs' -> SemanticModel -> Module
typesModule docs model = Module
    { modName    = safeModule model "Types"
    , modDoc     = Just "Types shared by the safe API: enums, IDs, fixed-size byte strings, and handles."
    , modPragmas = ["GeneralizedNewtypeDeriving", "PatternSynonyms"]
    , modExports = Just (concat [ ExportSection title : items | (title, items) <- exportGroups model, not (null items) ])
    , modImports = importsFor scope [] decls
    , modDecls   = decls
    }
  where
    decls = typesDecls docs model
    scope = baseScope (safeModule model "Marshal")
        <> scopeOf (rawModule model "Types") [ handleName r <> s | r <- resources model, s <- ["Ptr", "Struct"] ]
        <> scopeOf (safeModule model "Constants") (map snd (constantNames model))

safeHandles :: SemanticModel -> [SResource]
safeHandles model = [ r | r <- resources model, resourceName r `elem` handleResources model ]

typesDecls :: Docs' -> SemanticModel -> [Decl]
typesDecls (doc, memberDoc) model =
    concatMap enum (enums model)
    ++ concatMap idNewtypeDecl (idTypes model)
    ++ map unit (scalarTypes model)
    ++ concatMap fixedBytes (arrayTypes model)
    ++ map handle (safeHandles model)
  where
    -- C passes these as @uint32_t@. Clients can supply values absent from the
    -- header.
    enum e
        | isOpenEnum e =
            let name = typeName (enumSemanticName e)
            in NewtypeDecl Nothing name (TCon "Word32")
                   (["Eq", "Ord", "Read", "Show"] ++ ["Bits" | enumKind e == FlagsEnum])
               : [ PatternSynonym (memberDoc (enumName e) (enumMemberCName mem))
                     (constructor e mem) (TCon name) (App (Var name) [Lit (fromIntegral (enumMemberValue mem))])
                 | mem <- enumMembers e ]
        | otherwise =
            let members = filter (not . isOk) (enumMembers e)
                name = typeName (enumSemanticName e)
            in [ DataDecl Nothing name
                    [ Con (constructor e mem) (memberDoc (enumName e) (enumMemberCName mem)) []
                    | mem <- members ]
                    ["Eq", "Ord", "Enum", "Bounded", "Read", "Show"]
               , Instance "CEnum" name $
                    [ Binding "toCEnum" [PCon (constructor e mem) []] (Lit (fromIntegral (enumMemberValue mem)))
                    | mem <- members ]
                    ++ [ Binding "fromCEnum" [PLit (fromIntegral (enumMemberValue mem))] (Var (constructor e mem))
                       | mem <- members ]
                    ++ [ Binding "fromCEnum" [PVar "n"]
                            (App (Var "unknownCEnum") [Str (enumName e), Var "n"]) ]
               ]
      where
        isOk mem = isErrorEnum e && enumMemberValue mem == 0

    constructor e mem = typeName (enumSemanticName e) <> typeName (enumMemberName mem)

    unit u = NewtypeDecl (doc (scalarCName u)) (unitNewtype (scalarName u)) (underlying (scalarType u)) ["Eq", "Ord", "Read", "Show"]
    idNewtypeDecl i =
        [ NewtypeDecl Nothing (typeName (idName i)) (underlying (idType i)) ["Eq", "Ord", "Read", "Show"] ]
    underlying t = case t of
        SUInt n -> TCon ("Word" <> Text.pack (show n))
        SInt n  -> TCon ("Int" <> Text.pack (show n))
        _       -> TCon "Word32"

    fixedBytes (size, name) =
        let ty = typeName name
            sizeName = valueName size
        in [ NewtypeDecl (Just ("'" <> sizeName <> "' bytes; construct with '" <> safeModule model "Marshal" <> ".fromBytes'."))
                ty (TCon "ByteString") ["Eq", "Ord", "Read", "Show"]
           , Instance "FixedBytes" ty
                [ Binding "fixedSize" [PWild] (Var sizeName)
                , Binding "toBytes" [PCon ty [PVar "bytes"]] (Var "bytes")
                , Binding "unsafeFromBytes" [] (Var ty)
                ]
           ]

    -- Store a handler registry in handles with callbacks. Standalone handles
    -- only need a finaliser.
    handle r
        | K.keepsHandler model r = DataDecl (constructorDoc r) (handleName r)
            [Con (handleName r) Nothing [TCon (handleName r <> "Ptr"), TCon "CallbackRegistry"]] []
        | resourceName r `elem` foreignPtrHandles model =
            NewtypeDecl Nothing (handleName r)
                (TApp (TCon "ForeignPtr") [TCon (handleName r <> "Struct")]) []
        | otherwise = NewtypeDecl Nothing (handleName r) (TCon (handleName r <> "Ptr")) []
    constructorDoc r = case [ m | m <- methods r, methodRole m == Constructor ] of
        m : _ -> doc (methodName m)
        []    -> Nothing

