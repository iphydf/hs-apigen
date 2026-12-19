{-# LANGUAGE OverloadedStrings #-}
-- | Generate Go types for C constants, byte arrays, IDs, units, and enums.
-- Only types from the package headers are emitted.
module Apigen.Language.Go.Types
    ( typeFiles
    , enumTypeName
    , arrayTypeName
    , idTypeName
    , unitTypeName
    ) where

import qualified Apigen.Knowledge           as K
import           Apigen.Language.Go.Names
import           Apigen.Language.Go.Package
import           Apigen.Model               (variantTags)
import           Apigen.Namespace           (nameWords, namespaces,
                                             stripNamespace)
import           Apigen.Semantic
import           Data.Char                  (toLower)
import           Data.List                  (find)
import           Data.Maybe                 (fromMaybe, isJust, isNothing,
                                             listToMaybe)
import           Data.Text                  (Text)
import qualified Data.Text                  as Text
import           System.FilePath            (takeFileName)

-- | Generate @types.go@ for each package that has types.
typeFiles :: SemanticModel -> [(FilePath, Text)]
typeFiles model =
    [ (goFile p "types.go", typesFile model p t)
    | p <- packages model
    , let t = typesOf model p
    , not (nothing t)
    ]

-- | Types for a single package.
data Types = Types
    { tConstants :: [SConstantModel]
    , tArrays    :: [(Text, Text)]
    , tIds       :: [SIdTypeModel]
    , tUnits     :: [SScalarTypeModel]
    , tEnums     :: [SEnumModel]
    }

nothing :: Types -> Bool
nothing t = null (tConstants t) && null (tArrays t) && null (tIds t) && null (tUnits t) && null (tEnums t)

typesOf :: SemanticModel -> Package -> Types
typesOf model p = Types
    { tConstants = [ c | c <- constants model, mine (constantFile c)
                   , constantName c `notElem` map fst (arrayTypes model)
                   , not (K.isVersionConstant model (constantName c)) ]
    , tArrays    = [ a | a@(size, _) <- arrayTypes model, Just c <- [constantOf size], mine (constantFile c) ]
    , tIds       = [ i | Just p == root, i <- idTypes model ]
    , tUnits     = [ u | u <- scalarTypes model, mine (scalarFile u) ]
    , tEnums     = [ e | e <- enums model, mine (enumFile e), enumKind e /= ErrorEnum
                   , enumName e `notElem` variantTags model ]
    }
  where
    mine f = packageOf model f == p
    root = listToMaybe (packages model)
    constantOf n = find ((== n) . constantName) (constants model)

typesFile :: SemanticModel -> Package -> Types -> Text
typesFile model p t = Text.unlines $
    fileHeader model p (map file (tConstants t) ++ map (file . arrayFile) (tArrays t) ++ map (fileOf . enumFile) (tEnums t))
    ++ imports
    ++ constantDecls model t
    ++ concatMap (arrayDecl model) (tArrays t)
    ++ concat [ ["", "type " <> idTypeName (idName i) <> " " <> goType (idType i)] | i <- tIds t ]
    ++ concat [ ["", "type " <> unitTypeName model (scalarName u) <> " " <> goType (scalarType u)] | u <- tUnits t ]
    ++ concatMap (enumDecl model) (tEnums t)
    ++ helpers
  where
    file = fileOf . constantFile
    fileOf = Text.pack . takeFileName . Text.unpack
    arrayFile (size, _) = fromMaybe (SConstantModel "" 0 "") (find ((== size) . constantName) (constants model))
    shown = filter (not . secret model) (tArrays t)
    named = filter (isJust . K.toStringFunction model) (tEnums t)
    listed = filter (isNothing . K.toStringFunction model) (tEnums t)
    hexes = not (null shown)
    imports = goImports $
        [ "encoding/hex" | hexes ]
        ++ [ "fmt" | hexes || not (null listed) ]
        ++ [ "strings" | hexes || any ((== FlagsEnum) . enumKind) listed ]
        ++ [ goModule (targets model) <> "/internal/cname" | not (null named) ]
    helpers =
        [ line | hexes, line <-
            [ ""
            , "func hexString(b []byte) string {"
            , "\treturn strings.ToUpper(hex.EncodeToString(b))"
            , "}"
            , ""
            , "func parseHex(dst []byte, s, what string) error {"
            , "\tif hex.DecodedLen(len(s)) != len(dst) {"
            , "\t\treturn fmt.Errorf(\"" <> pkgName p <> ": %s must be %d hex digits, not %d\", what, 2*len(dst), len(s))"
            , "\t}"
            , "\tif _, err := hex.Decode(dst, []byte(s)); err != nil {"
            , "\t\treturn fmt.Errorf(\"" <> pkgName p <> ": %s: %w\", what, err)"
            , "\t}"
            , "\treturn nil"
            , "}"
            ] ]
        ++ [ line | not (null named), line <-
            [ ""
            , "// enumString returns the String value for an enum type named typeName."
            , "func enumString(s *C.char, prefix, typeName string, value uint32) string {"
            , "\treturn cname.String(C.GoString(s), prefix, typeName, value)"
            , "}"
            ] ]

-- | Format Go file imports with standard library packages first.
goImports :: [Text] -> [Text]
goImports [] = []
goImports [i] = ["import \"" <> i <> "\"", ""]
goImports is = ["import ("] ++ map quote std ++ [ "" | not (null std), not (null other) ] ++ map quote other ++ [")", ""]
  where
    (std, other) = (filter (not . Text.isInfixOf ".") is, filter (Text.isInfixOf ".") is)
    quote i = "\t\"" <> i <> "\""

constantDecls :: SemanticModel -> Types -> [Text]
constantDecls model t = case tConstants t of
    []  -> []
    [c] -> ["", "const " <> name c <> " = C." <> constantName c]
    cs  -> ["", "const ("] ++ [ "\t" <> name c <> " = C." <> constantName c | c <- cs ] ++ [")"]
  where
    name = pascal . nameWords . stripNamespace (namespaces model) . constantName

secret :: SemanticModel -> (Text, Text) -> Bool
secret model (_, name) = name `elem` map (stripNamespace (namespaces model)) (K.secretArrays model)

-- | Generate a byte array type. Unless it holds a secret, it also gets a
-- String method and a Parse function for hex.
arrayDecl :: SemanticModel -> (Text, Text) -> [Text]
arrayDecl model a@(size, name) =
    [ "", "type " <> t <> " [C." <> size <> "]byte" ]
    ++ (if secret model a then [] else
        [ ""
        , "func (" <> v <> " " <> t <> ") String() string { return hexString(" <> v <> "[:]) }"
        , ""
        , "func Parse" <> t <> "(s string) (" <> t <> ", error) {"
        , "\tvar " <> v <> " " <> t
        , "\treturn " <> v <> ", parseHex(" <> v <> "[:], s, \"" <> phrase (nameWords name) <> "\")"
        , "}"
        ])
  where
    t = arrayTypeName name
    v = receiver t

-- | Get the Go type of a byte array: @Public_Key@ is @PublicKey@.
arrayTypeName :: Text -> Text
arrayTypeName = pascal . nameWords

-- | Get the Go type of an id: @Friend_Number@ is @FriendNumber@.
idTypeName :: Text -> Text
idTypeName = pascal . nameWords

-- | Get the Go type of a unit: @Av_Bit_Rate@ is @BitRate@.
unitTypeName :: SemanticModel -> Text -> Text
unitTypeName model = pascal . nameWords . stripNamespace (namespaces model)

-- | Get the Go type of an enum: @Lib_User_Status@ is @UserStatus@.
enumTypeName :: SemanticModel -> Text -> Text
enumTypeName model = pascal . nameWords . stripNamespace (namespaces model)

goType :: SType -> Text
goType (SUInt n) = "uint" <> Text.pack (show n)
goType (SInt n)  = "int" <> Text.pack (show n)
goType SBool     = "bool"
goType t         = error ("Go: no Go type for " <> show t)

-- | Get the receiver name for the methods of a type: its first letter.
receiver :: Text -> Text
receiver = Text.map toLower . Text.take 1

-- | Generate an enum type with a constant for each value and a String method.
-- String uses the C to_string function if there is one; otherwise it uses its
-- own list of names.
enumDecl :: SemanticModel -> SEnumModel -> [Text]
enumDecl model e =
    [ "", "type " <> t <> " uint32", "", "const (" ]
    ++ [ "\t" <> value m <> " " <> t <> " = C." <> enumMemberCName m | m <- enumMembers e ]
    ++ [ ")" ]
    ++ case (K.toStringFunction model e, enumKind e) of
        (Just f, _) ->
            [ ""
            , "func (" <> v <> " " <> t <> ") String() string {"
            , "\treturn enumString(C." <> f <> "(C." <> enumName e <> "(" <> v <> ")), \"" <> prefix <> "\", \"" <> t <> "\", uint32(" <> v <> "))"
            , "}"
            ]
        (Nothing, FlagsEnum) ->
            [ ""
            , "var " <> names <> " = []struct {"
            , "\tflag " <> t
            , "\tname string"
            , "}{"
            ]
            ++ [ "\t{" <> value m <> ", \"" <> memberWords m <> "\"}," | m <- bits ]
            ++ [ "}"
               , ""
               , "func (" <> v <> " " <> t <> ") String() string {"
               , "\tvar names []string"
               , "\tfor _, entry := range " <> names <> " {"
               , "\t\tif " <> v <> "&entry.flag != 0 {"
               , "\t\t\tnames = append(names, entry.name)"
               , "\t\t\t" <> v <> " &^= entry.flag"
               , "\t\t}"
               , "\t}"
               , "\tif " <> v <> " != 0 {"
               , "\t\tnames = append(names, fmt.Sprintf(\"0x%x\", uint32(" <> v <> ")))"
               , "\t}"
               , "\tif names == nil {"
               , "\t\treturn \"" <> maybe "0" memberWords zero <> "\""
               , "\t}"
               , "\treturn strings.Join(names, \"|\")"
               , "}"
               ]
        (Nothing, _) ->
            [ ""
            , "var " <> names <> " = map[" <> t <> "]string{"
            ]
            ++ [ "\t" <> value m <> ": \"" <> memberWords m <> "\"," | m <- enumMembers e ]
            ++ [ "}"
               , ""
               , "func (" <> v <> " " <> t <> ") String() string {"
               , "\tif name, ok := " <> names <> "[" <> v <> "]; ok {"
               , "\t\treturn name"
               , "\t}"
               , "\treturn fmt.Sprintf(\"" <> t <> "(%d)\", uint32(" <> v <> "))"
               , "}"
               ]
  where
    t = enumTypeName model (enumName e)
    v = receiver t
    names = camel (nameWords (stripNamespace (namespaces model) (enumName e))) <> "Names"
    value m = t <> pascal (nameWords (enumMemberName m))
    memberWords = phrase . nameWords . enumMemberName
    zero = find ((== 0) . enumMemberValue) (enumMembers e)
    bits = filter ((/= 0) . enumMemberValue) (enumMembers e)
    prefix = case enumMembers e of
        m : _ -> Text.dropEnd (Text.length (enumMemberName m)) (enumMemberCName m)
        []    -> Text.toUpper (enumName e) <> "_"
