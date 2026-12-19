{-# LANGUAGE OverloadedStrings #-}
module Apigen.Parser.CompatSpec (spec) where

import           Test.Hspec           (Spec, describe, it, shouldBe)

import           Apigen.Parser.Compat (useCompatForms)
import           Data.Fix             (Fix (..), foldFix)
import           Data.Text            (Text)
import qualified Data.Text            as Text
import           Language.Cimple      (Lexeme (..), Node, NodeF (..),
                                       lexemeText)
import           Language.Cimple.IO   (parseText)


mustParse :: MonadFail m => FilePath -> [Text] -> m (FilePath, [Node (Lexeme Text)])
mustParse file code =
    case parseText $ Text.unlines code of
        Left err -> fail err
        Right ok -> return (file, ok)


-- | Get the name and parameter count of each declared function.
functions :: Node (Lexeme Text) -> [(Text, Int)]
functions = foldFix go
  where
    go (FunctionPrototype _ name params) = [(lexemeText name, length params)]
    go n                                 = concat n


spec :: Spec
spec =
    describe "useCompatForms" $
        it "declares the old form of a function under the plain name" $ do
            tu <- mustParse "foo.h"
                [ "typedef struct Foo Foo;"
                , "/** Write the name to a buffer of name_size bytes. */"
                , "bool foo_get_name(const Foo *foo, uint8_t name[], size_t name_size, Foo_Err *error);"
                , "//!TOKSTYLE-"
                , "#ifndef DOXYGEN_IGNORE"
                , "#define foo_get_name(...) PICK_(__VA_ARGS__, foo_get_name_new, foo_get_name)(__VA_ARGS__)"
                , "/* The old form. */"
                , "void foo_get_name(const Foo *foo, uint8_t *name);"
                , "uint32_t foo_old_size(void);"
                , "#endif"
                , "//!TOKSTYLE+"
                ]
            map (concatMap functions . snd) (useCompatForms [tu])
                `shouldBe` [[("foo_get_name", 2)]]
