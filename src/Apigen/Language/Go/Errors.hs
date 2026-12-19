{-# LANGUAGE OverloadedStrings #-}
-- | Go errors. Each C error enum becomes a type with a constant for each
-- error except OK. If C has a to_string function for the enum, the error
-- text comes from that.
module Apigen.Language.Go.Errors
    ( errorFiles
    ) where

import qualified Apigen.Knowledge           as K
import           Apigen.Language.Go.Names
import           Apigen.Language.Go.Package
import           Apigen.Model               (allMethods, errorMembers, findEnum)
import           Apigen.Namespace           (errorStem, nameWords, namespaceOf,
                                             namespaces)
import           Apigen.Semantic
import           Data.Maybe                 (fromMaybe, isJust, isNothing,
                                             listToMaybe)
import           Data.Text                  (Text)
import qualified Data.Text                  as Text
import           System.FilePath            (takeFileName)

-- | Generate @errors.go@ for each package that has errors.
errorFiles :: SemanticModel -> [(FilePath, Text)]
errorFiles model =
    [ (goFile p "errors.go", errorsFile model p es)
    | p <- packages model
    , let es = filter ((== p) . packageOf model . enumFile) used
    , not (null es)
    ]
  where
    used = [ e | e <- enums model, enumKind e == ErrorEnum, enumName e `elem` given ]
    given = [ enumName e | (_, m) <- allMethods model, Just n <- [methodErrorType m], Just e <- [findEnum model n] ]

errorsFile :: SemanticModel -> Package -> [SEnumModel] -> Text
errorsFile model p es = Text.unlines $
    fileHeader model p (map (Text.pack . takeFileName . Text.unpack . enumFile) es)
    ++ imports
    ++ [ "type " <> iface <> " interface {"
       , "\t~uint32"
       , "\terror"
       , "}"
       , ""
       , "// toError returns nil for the OK value, which is always 0."
       , "func toError[E " <> iface <> "](code uint32) error {"
       , "\tif code == 0 {"
       , "\t\treturn nil"
       , "\t}"
       , "\treturn E(code)"
       , "}"
       ]
    ++ concat [ errorStringFunc model p e m | e : _ <- [named], m : _ <- [errorMembers e] ]
    ++ (if null unnamed then [] else errorTextFunc p)
    ++ concatMap (errorType model) es
  where
    nss = namespaces model
    named = filter (isJust . K.toStringFunction model) es
    unnamed = filter (isNothing . K.toStringFunction model) es
    iface = fromMaybe "" (namespaceOf nss . enumName =<< listToMaybe es) <> "Error"
    imports = case (null named, null unnamed) of
        (False, True) -> [cname, ""]
        (True, False) -> ["import \"fmt\"", ""]
        _             -> ["import (", "\t\"fmt\"", "", "\t" <> Text.drop 7 cname, ")", ""]
    cname = "import \"" <> goModule (targets model) <> "/internal/cname\""

-- | Format error text using the C to_string function.
errorStringFunc :: SemanticModel -> Package -> SEnumModel -> SEnumMember -> [Text]
errorStringFunc model p e m =
    [ ""
    , "// errorString converts a C error name, such as"
    , "// \"" <> enumMemberCName m <> "\" for prefix \"" <> prefixOf e <> "\", into"
    , "// \"" <> pkgName p <> ": " <> operationOf (namespaces model) e <> ": " <> phrase (nameWords (enumMemberName m)) <> "\"."
    , "func errorString(s *C.char, prefix string, code uint32) string {"
    , "\treturn cname.Error(\"" <> pkgName p <> "\", C.GoString(s), prefix, code)"
    , "}"
    ]

-- | Generate error strings from enum names when C provides no to_string
-- function.
errorTextFunc :: Package -> [Text]
errorTextFunc p =
    [ ""
    , "// errorText formats an error from the words of its name. Unknown"
    , "// errors use their number instead."
    , "func errorText[E ~uint32](op string, names map[E]string, e E) string {"
    , "\tif name, ok := names[e]; ok {"
    , "\t\treturn \"" <> pkgName p <> ": \" + op + \": \" + name"
    , "\t}"
    , "\treturn fmt.Sprintf(\"" <> pkgName p <> ": %s: error %d\", op, uint32(e))"
    , "}"
    ]

errorType :: SemanticModel -> SEnumModel -> [Text]
errorType model e =
    [ "", "type " <> name <> " uint32", "" ]
    ++ values
    ++ [ "" , "func (e " <> name <> ") Error() string {" ]
    ++ body
    ++ [ "}" ]
  where
    nss = namespaces model
    name = errorTypeName nss (enumName e)
    value m = errorValueName nss (enumName e) (enumMemberName m)
    values = case errorMembers e of
        [m] -> ["const " <> value m <> " " <> name <> " = C." <> enumMemberCName m]
        ms  -> ["const ("] ++ [ "\t" <> value m <> " " <> name <> " = C." <> enumMemberCName m | m <- ms ] ++ [")"]
    body = case K.toStringFunction model e of
        Just f ->
            [ "\treturn errorString(C." <> f <> "(C." <> enumName e <> "(e)), \"" <> prefixOf e <> "\", uint32(e))" ]
        Nothing ->
            [ "\treturn errorText(\"" <> operation e <> "\", map[" <> name <> "]string{" ]
            ++ [ "\t\t" <> value m <> ": \"" <> phrase (nameWords (enumMemberName m)) <> "\"," | m <- errorMembers e ]
            ++ [ "\t}, e)" ]
    operation = operationOf nss

-- | Get the operation words for an error enum (e.g. @friend add@ for
-- @Lib_Err_Friend_Add@).
operationOf :: [Text] -> SEnumModel -> Text
operationOf nss e = phrase (nameWords (fromMaybe (enumName e) (errorStem nss (enumName e))))

-- | Get the common prefix of the C enumerators: @LIB_ERR_FRIEND_ADD_@.
prefixOf :: SEnumModel -> Text
prefixOf e = case enumMembers e of
    m : _ -> Text.dropEnd (Text.length (enumMemberName m)) (enumMemberCName m)
    []    -> Text.toUpper (enumName e) <> "_"
