{-# LANGUAGE OverloadedStrings #-}
-- | Verify header checks using naming and shape patterns regardless of library
-- name. Tests use a small synthetic @foo@ library with targeted mutations and
-- validate the real headers as a whole across versions.
module Apigen.CheckSpec (spec) where

import           Control.Monad                   (filterM, foldM, unless)
import           System.Directory                (doesFileExist)
import           Test.Hspec                      (Spec, describe, it,
                                                  pendingWith, runIO, shouldBe)

import           Apigen.Check                    (check)
import           Apigen.Parser                   (parseModel)
import qualified Apigen.Parser.Semantic          as Semantic
import qualified Apigen.Semantic                 as S
import qualified Data.ByteString                 as BS
import           Data.Text                       (Text)
import qualified Data.Text                       as Text
import qualified Data.Text.Encoding              as Text
import           Language.Cimple.IO              (parseText)
import           Language.Cimple.TranslationUnit (TranslationUnit)

-- From data = ["//c-toxcore:public_headers"]: the headers the bindings read,
-- and tox_dispatch.h.
headers :: [FilePath]
headers =
    [ "c-toxcore/tox/tox.h"
    , "c-toxcore/tox/tox_attributes.h"
    , "c-toxcore/tox/tox_dispatch.h"
    , "c-toxcore/tox/tox_event.h"
    , "c-toxcore/tox/tox_events.h"
    , "c-toxcore/tox/tox_log_level.h"
    , "c-toxcore/tox/tox_options.h"
    , "c-toxcore/tox/toxav.h"
    , "c-toxcore/tox/toxencryptsave.h"
    ]

-- | Read UTF-8 header files regardless of locale.
readUtf8 :: FilePath -> IO Text
readUtf8 = fmap Text.decodeUtf8 . BS.readFile

mustParse :: FilePath -> Text -> IO (TranslationUnit Text)
mustParse file code = either fail (\ok -> return (file, ok)) (parseText code)

-- | Check headers for problems, resolving symbols against context headers (like
-- @--context@).
problemsIn :: [(FilePath, Text)] -> [(FilePath, Text)] -> IO [Text]
problemsIn files context = do
    units <- mapM (uncurry mustParse) files
    contextUnits <- mapM (uncurry mustParse) context
    let model = parseModel units
        sem = Semantic.toSemantic False model
        withContext
            | null context = id
            | otherwise = Semantic.withContext (Semantic.toSemantic False (parseModel (units ++ contextUnits)))
    return $ map S.message (check (withContext sem) model)

-- | Minimal test header following new conventions: a handle, @uint32_t@ sizes,
-- a sized buffer getter, an id type, and callback events.
foo :: Text
foo = Text.unlines
    [ "#ifndef FOO_H"
    , "#define FOO_H"
    , ""
    , "#include <stdbool.h>"
    , "#include <stdint.h>"
    , ""
    , "typedef struct Foo Foo;"
    , ""
    , "#define FOO_KEY_SIZE 32"
    , ""
    , "uint32_t foo_key_size(void);"
    , ""
    , "#define FOO_VERSION_MAJOR 0"
    , ""
    , "uint32_t foo_version_major(void);"
    , ""
    , "typedef uint8_t Foo_Key[FOO_KEY_SIZE];"
    , ""
    , "typedef uint32_t Foo_Peer_Number;"
    , ""
    , "typedef enum Foo_Err_New {"
    , "    FOO_ERR_NEW_OK,"
    , "    FOO_ERR_NEW_MALLOC,"
    , "} Foo_Err_New;"
    , ""
    , "const char *_Nonnull foo_err_new_to_string(Foo_Err_New value);"
    , ""
    , "Foo *_Nullable foo_new(Foo_Err_New *_Nullable error);"
    , ""
    , "void foo_kill(Foo *_Nullable foo);"
    , ""
    , "typedef enum Foo_Connection {"
    , "    FOO_CONNECTION_NONE,"
    , "    FOO_CONNECTION_UDP,"
    , "} Foo_Connection;"
    , ""
    , "const char *_Nonnull foo_connection_to_string(Foo_Connection value);"
    , ""
    , "Foo_Connection foo_get_connection(const Foo *_Nonnull foo);"
    , ""
    , "uint32_t foo_get_nospam(const Foo *_Nonnull foo);"
    , ""
    , "void foo_set_nospam(Foo *_Nonnull foo, uint32_t nospam);"
    , ""
    , "void foo_get_key(const Foo *_Nonnull foo, Foo_Key _Nonnull key);"
    , ""
    , "typedef enum Foo_Err_Set_Info {"
    , "    FOO_ERR_SET_INFO_OK,"
    , "    FOO_ERR_SET_INFO_NULL,"
    , "    FOO_ERR_SET_INFO_TOO_LONG,"
    , "} Foo_Err_Set_Info;"
    , ""
    , "const char *_Nonnull foo_err_set_info_to_string(Foo_Err_Set_Info value);"
    , ""
    , "bool foo_set_name(Foo *_Nonnull foo, const uint8_t name[_Nullable], uint32_t length, Foo_Err_Set_Info *_Nullable error);"
    , ""
    , "bool foo_set_status(Foo *_Nonnull foo, const uint8_t status[_Nullable], uint32_t length, Foo_Err_Set_Info *_Nullable error);"
    , ""
    , "uint32_t foo_get_name_size(const Foo *_Nonnull foo);"
    , ""
    , "typedef enum Foo_Err_Get_Name {"
    , "    FOO_ERR_GET_NAME_OK,"
    , "    FOO_ERR_GET_NAME_TOO_SMALL,"
    , "} Foo_Err_Get_Name;"
    , ""
    , "const char *_Nonnull foo_err_get_name_to_string(Foo_Err_Get_Name value);"
    , ""
    , "bool foo_get_name(const Foo *_Nonnull foo, uint8_t name[_Nullable], uint32_t name_size, Foo_Err_Get_Name *_Nullable error);"
    , ""
    , "typedef enum Foo_Err_Peer_Add {"
    , "    FOO_ERR_PEER_ADD_OK,"
    , "    FOO_ERR_PEER_ADD_NULL,"
    , "    FOO_ERR_PEER_ADD_MALLOC,"
    , "} Foo_Err_Peer_Add;"
    , ""
    , "const char *_Nonnull foo_err_peer_add_to_string(Foo_Err_Peer_Add value);"
    , ""
    , "Foo_Peer_Number foo_peer_add(Foo *_Nonnull foo, const Foo_Key _Nullable key, Foo_Err_Peer_Add *_Nullable error);"
    , ""
    , "typedef enum Foo_Err_Peer_Delete {"
    , "    FOO_ERR_PEER_DELETE_OK,"
    , "    FOO_ERR_PEER_DELETE_PEER_NOT_FOUND,"
    , "} Foo_Err_Peer_Delete;"
    , ""
    , "const char *_Nonnull foo_err_peer_delete_to_string(Foo_Err_Peer_Delete value);"
    , ""
    , "bool foo_peer_delete(Foo *_Nonnull foo, Foo_Peer_Number peer_number, Foo_Err_Peer_Delete *_Nullable error);"
    , ""
    , "bool foo_peer_exists(const Foo *_Nonnull foo, Foo_Peer_Number peer_number);"
    , ""
    , "typedef void foo_peer_status_cb(Foo *_Nonnull foo, Foo_Peer_Number peer_number, Foo_Connection connection,"
    , "                                void *_Nullable user_data);"
    , ""
    , "void foo_callback_peer_status(Foo *_Nonnull foo, foo_peer_status_cb *_Nullable callback);"
    , ""
    , "typedef void foo_peer_typing_cb(Foo *_Nonnull foo, Foo_Peer_Number peer_number, bool typing, void *_Nullable user_data);"
    , ""
    , "void foo_callback_peer_typing(Foo *_Nonnull foo, foo_peer_typing_cb *_Nullable callback);"
    , ""
    , "#endif /* FOO_H */"
    ]

fooEvent :: Text
fooEvent = Text.unlines
    [ "#ifndef FOO_EVENT_H"
    , "#define FOO_EVENT_H"
    , ""
    , "#include <stdbool.h>"
    , "#include <stdint.h>"
    , ""
    , "#include \"foo.h\""
    , ""
    , "typedef struct Foo_Event_Peer_Status Foo_Event_Peer_Status;"
    , "uint32_t foo_event_peer_status_get_peer_number("
    , "    const Foo_Event_Peer_Status *_Nonnull peer_status);"
    , "Foo_Connection foo_event_peer_status_get_connection("
    , "    const Foo_Event_Peer_Status *_Nonnull peer_status);"
    , ""
    , "typedef struct Foo_Event_Peer_Typing Foo_Event_Peer_Typing;"
    , "uint32_t foo_event_peer_typing_get_peer_number("
    , "    const Foo_Event_Peer_Typing *_Nonnull peer_typing);"
    , "bool foo_event_peer_typing_get_typing("
    , "    const Foo_Event_Peer_Typing *_Nonnull peer_typing);"
    , ""
    , "typedef enum Foo_Event_Type {"
    , "    FOO_EVENT_TYPE_PEER_STATUS = 0,"
    , "    FOO_EVENT_TYPE_PEER_TYPING = 1,"
    , "    FOO_EVENT_TYPE_INVALID = 255,"
    , "} Foo_Event_Type;"
    , ""
    , "const char *_Nonnull foo_event_type_to_string(Foo_Event_Type value);"
    , ""
    , "typedef struct Foo_Event Foo_Event;"
    , ""
    , "Foo_Event_Type foo_event_get_type(const Foo_Event *_Nonnull event);"
    , ""
    , "const Foo_Event_Peer_Status *_Nullable foo_event_get_peer_status("
    , "    const Foo_Event *_Nonnull event);"
    , "const Foo_Event_Peer_Typing *_Nullable foo_event_get_peer_typing("
    , "    const Foo_Event *_Nonnull event);"
    , ""
    , "#endif /* FOO_EVENT_H */"
    ]

-- | Check @foo@ after replacing the given snippets in @foo.h@.
fooWith :: [(Text, Text)] -> IO [Text]
fooWith edits = do
    header <- edited "foo.h" edits foo
    problemsIn [("foo.h", header), ("foo_event.h", fooEvent)] []

-- | Legacy variant of @foo@ with @size_t@ and separate size getters. Checks
-- recognise legacy headers by name, so we use @tox@.
oldShape :: [(Text, Text)]
oldShape =
    [ ("#include <stdint.h>", "#include <stddef.h>\n#include <stdint.h>")
    , ("bool foo_get_name(const Foo *_Nonnull foo, uint8_t name[_Nullable], uint32_t name_size, Foo_Err_Get_Name *_Nullable error);"
      , "void foo_get_name(const Foo *_Nonnull foo, uint8_t name[_Nullable]);")
    , ("uint32_t foo_get_name_size(", "size_t foo_get_name_size(")
    , ("Foo_Connection connection,\n", "Foo_Connection connection, const uint8_t note[_Nullable], size_t length,\n")
    ]

-- | The event also includes the note.
oldEventShape :: [(Text, Text)]
oldEventShape =
    [ ( "Foo_Connection foo_event_peer_status_get_connection(\n    const Foo_Event_Peer_Status *_Nonnull peer_status);\n"
      , "Foo_Connection foo_event_peer_status_get_connection(\n    const Foo_Event_Peer_Status *_Nonnull peer_status);\n"
        <> "const uint8_t *_Nullable foo_event_peer_status_get_note(\n    const Foo_Event_Peer_Status *_Nonnull peer_status);\n"
        <> "uint32_t foo_event_peer_status_get_note_length(\n    const Foo_Event_Peer_Status *_Nonnull peer_status);\n")
    ]

asTox :: Text -> Text
asTox = Text.replace "foo" "tox" . Text.replace "Foo" "Tox" . Text.replace "FOO" "TOX"

-- | Check the legacy header after replacing the given snippets.
oldWith :: [(Text, Text)] -> IO [Text]
oldWith edits = do
    header <- edited "tox.h" edits . asTox =<< edited "foo.h" oldShape foo
    event <- asTox <$> edited "foo_event.h" oldEventShape fooEvent
    problemsIn [("tox.h", header), ("tox_event.h", event)] []

edited :: FilePath -> [(Text, Text)] -> Text -> IO Text
edited file edits header = foldM step header edits
  where
    step t (a, b) = do
        unless (a `Text.isInfixOf` t) $ fail (file <> " has no " <> Text.unpack a)
        return (Text.replace a b t)

spec :: Spec
spec = describe "check" $ do
    patterns
    realHeaders

-- | Check the real c-toxcore headers. This only runs under Bazel (which
-- provides the headers), so @stack test@ skips it.
realHeaders :: Spec
realHeaders = do
    missing <- runIO $ filterM (fmap not . doesFileExist) ("c-toxcore/tox/tox_private.h" : headers)
    if null missing
        then do
            it "finds no problems in the public headers" $ do
                files <- mapM (\f -> (,) f <$> readUtf8 f) headers
                private <- readUtf8 "c-toxcore/tox/tox_private.h"
                problemsIn files [("c-toxcore/tox/tox_private.h", private)] >>= (`shouldBe` [])

            it "finds no problems when checking tox.h alone" $ do
                tox <- readUtf8 "c-toxcore/tox/tox.h"
                problemsIn [("tox.h", tox)] [] >>= (`shouldBe` [])
        else it "checks the public headers" $
            pendingWith $ "Missing toxcore headers: " ++ show missing

patterns :: Spec
patterns = do
    it "finds no problems in a library that follows the conventions" $
        fooWith [] >>= (`shouldBe` [])

    it "finds no problems in a legacy header keeping its old patterns" $
        oldWith [] >>= (`shouldBe` [])

    it "finds an error enum not starting with OK" $
        fooWith [("typedef enum Foo_Err_New {\n", "typedef enum Foo_Err_New {\n    FOO_ERR_NEW_FIRST,\n")]
            >>= (`shouldBe` ["Foo_Err_New: first value of an error enum must be ..._OK (0)"])

    it "finds an enum value not starting with the enum name" $
        fooWith [("    FOO_CONNECTION_UDP,\n", "    FOO_UDP,\n")]
            >>= (`shouldBe` ["Foo_Connection: value FOO_UDP must start with FOO_CONNECTION_"])

    it "finds an enum missing to_string" $
        fooWith [("const char *_Nonnull foo_connection_to_string(Foo_Connection value);\n", "")]
            >>= (`shouldBe` ["Foo_Connection: enum is missing foo_connection_to_string"])

    it "finds a to_string not taking a value parameter" $
        fooWith [("foo_connection_to_string(Foo_Connection value)", "foo_connection_to_string(Foo_Connection connection)")]
            >>= (`shouldBe` ["foo_connection_to_string: must take only Foo_Connection value"])

    it "finds a name not starting with the header prefix" $
        fooWith [("uint32_t foo_get_nospam(", "uint32_t bar_get_nospam(")]
            >>= (`shouldBe` ["bar_get_nospam: name must start with foo, like the rest of foo.h"])

    it "finds an enum value not starting with the header prefix" $
        fooWith [("    FOO_ERR_GET_NAME_TOO_SMALL,\n", "    FOO_ERR_GET_NAME_TOO_SMALL,\n    BAR_ERR_GET_NAME_TOO_LONG,\n")]
            >>= (`shouldBe`
                [ "Foo_Err_Get_Name: value BAR_ERR_GET_NAME_TOO_LONG must start with FOO_ERR_GET_NAME_"
                , "Foo_Err_Get_Name: value BAR_ERR_GET_NAME_TOO_LONG must start with foo, like the rest of foo.h"
                ])

    it "finds a callback buffer with a length that isn't _Nullable" $
        oldWith [("const uint8_t note[_Nullable]", "const uint8_t note[_Nonnull]")]
            >>= (`shouldBe` ["tox_peer_status_cb: note is _Nonnull, but events pass NULL when the length is 0"])

    it "finds a _Nonnull pointer when the _NULL error documents passing NULL" $
        fooWith [("const Foo_Key _Nullable key", "const Foo_Key _Nonnull key")]
            >>= (`shouldBe` ["foo_peer_add: key is _Nonnull, but FOO_ERR_PEER_ADD_NULL documents passing NULL"])

    it "finds an error parameter not named error" $
        fooWith [("Foo_Err_Peer_Delete *_Nullable error);", "Foo_Err_Peer_Delete *_Nullable err);")]
            >>= (`shouldBe`
                [ "foo_peer_delete: error parameter must be last and named error"
                , "foo_peer_delete: takes peer_number, so it needs an error parameter to report that it doesn't exist"
                ])

    it "finds an error parameter that isn't last" $
        fooWith [("Foo_Peer_Number peer_number, Foo_Err_Peer_Delete *_Nullable error);", "Foo_Err_Peer_Delete *_Nullable error, Foo_Peer_Number peer_number);")]
            >>= (`shouldBe` ["foo_peer_delete: error parameter must be last and named error"])

    it "finds a callback without user_data" $
        fooWith [("Foo_Connection connection,\n                                void *_Nullable user_data);", "Foo_Connection connection);")]
            >>= (`shouldBe`
                [ "foo_peer_status_cb: last callback parameter must be void *user_data"
                , "foo_peer_status_cb: parameters must match event fields: peer_number, connection"
                ])

    it "finds user data not named user_data" $
        fooWith [("void *_Nullable user_data);\n\nvoid foo_callback_peer_status(", "void *_Nullable userdata);\n\nvoid foo_callback_peer_status(")]
            >>= (`shouldBe` ["foo_peer_status_cb: last callback parameter must be void *user_data"])

    it "finds an ID parameter not named after its type" $
        fooWith [("Foo_Peer_Number peer_number, Foo_Err_Peer_Delete", "Foo_Peer_Number peer_id, Foo_Err_Peer_Delete")]
            >>= (`shouldBe` ["foo_peer_delete: Foo_Peer_Number parameter name must end in peer_number"])

    it "finds a size constant missing a matching function" $
        fooWith [("uint32_t foo_key_size(void);", "uint32_t foo_key_length(void);")]
            >>= (`shouldBe` ["FOO_KEY_SIZE: constant is missing matching function foo_key_size"])

    it "finds any other constant missing a matching function" $
        fooWith [("uint32_t foo_version_major(void);", "uint32_t foo_major_version(void);")]
            >>= (`shouldBe` ["FOO_VERSION_MAJOR: constant is missing matching function foo_version_major"])

    it "finds a handle that isn't the first parameter" $
        fooWith [("void foo_set_nospam(Foo *_Nonnull foo, uint32_t nospam);", "void foo_set_nospam(uint32_t nospam, Foo *_Nonnull foo);")]
            >>= (`shouldBe` ["foo_set_nospam: handle must be the first parameter"])

    it "finds a getter taking a non-const handle" $
        fooWith [("uint32_t foo_get_nospam(const Foo *_Nonnull foo);", "uint32_t foo_get_nospam(Foo *_Nonnull foo);")]
            >>= (`shouldBe` ["foo_get_nospam: getter must take a const Foo"])

    it "finds a setter taking a const handle" $
        fooWith [("bool foo_set_name(Foo *_Nonnull foo,", "bool foo_set_name(const Foo *_Nonnull foo,")]
            >>= (`shouldBe` ["foo_set_name: setter must take a non-const Foo"])

    it "finds an array without a following length parameter" $
        fooWith [("bool foo_set_name(Foo *_Nonnull foo, const uint8_t name[_Nullable], uint32_t length,", "bool foo_set_name(Foo *_Nonnull foo, uint32_t length, const uint8_t name[_Nullable],")]
            >>= (`shouldBe` ["foo_set_name: array name must be followed by a length parameter"])

    it "finds a parameter with a different integer type for the same name" $
        fooWith [("const uint8_t name[_Nullable], uint32_t length,", "const uint8_t name[_Nullable], uint16_t length,")]
            >>= (`shouldBe` ["foo_set_status: parameter length is uint32_t, but uint16_t in foo_set_name"])

    it "finds an ID with no not-found value in the error enum" $
        fooWith [("FOO_ERR_PEER_DELETE_PEER_NOT_FOUND,", "FOO_ERR_PEER_DELETE_PEER_GONE,")]
            >>= (`shouldBe` ["foo_peer_delete: Foo_Err_Peer_Delete must have a not-found value for peer_number"])

    it "finds an ID parameter taken without an error parameter" $
        fooWith [("bool foo_peer_exists(", "bool foo_peer_is_there(")]
            >>= (`shouldBe` ["foo_peer_is_there: takes peer_number, so it needs an error parameter to report that it doesn't exist"])

    it "finds a callback missing a matching event" $
        fooWith [("void foo_callback_peer_status(",
                  "typedef void foo_peer_poke_cb(Foo *_Nonnull foo, Foo_Peer_Number peer_number, void *_Nullable user_data);\n"
                  <> "void foo_callback_peer_poke(Foo *_Nonnull foo, foo_peer_poke_cb *_Nullable callback);\n"
                  <> "void foo_callback_peer_status(")]
            >>= (`shouldBe` ["foo_callback_peer_poke: callback is missing matching event peer_poke"])

    it "finds a callback type taken by two functions" $
        fooWith [("void foo_callback_peer_status(Foo *_Nonnull foo, foo_peer_status_cb *_Nullable callback);",
                  "void foo_callback_peer_status(Foo *_Nonnull foo, foo_peer_status_cb *_Nullable callback);\n"
                  <> "void foo_set_peer_status_handler(Foo *_Nonnull foo, foo_peer_status_cb *_Nullable handler);")]
            >>= (`shouldBe` ["foo_peer_status_cb: exactly one function must take this callback type, not 2"])

    it "finds a size function with parameters not matching the getter" $
        fooWith [("uint32_t foo_get_name_size(const Foo *_Nonnull foo);", "uint32_t foo_get_name_size(const Foo *_Nonnull self);")]
            >>= (`shouldBe` ["foo_get_name: parameters other than name must match foo_get_name_size"])

    it "finds a bool function writing a buffer without an error parameter" $
        fooWith [("uint32_t name_size, Foo_Err_Get_Name *_Nullable error);", "uint32_t name_size);")]
            >>= (`shouldBe` ["foo_get_name: returns bool and writes name, so it needs an error parameter to report why it failed"])

    it "finds an output array in a new header without a size parameter" $
        fooWith [("uint8_t name[_Nullable], uint32_t name_size,", "uint8_t name[_Nullable],")]
            >>= (`shouldBe` ["foo_get_name: output array name must be followed by a size parameter"])

    it "finds size_t in a new header" $
        fooWith [("uint32_t foo_get_name_size(", "size_t foo_get_name_size(")]
            >>= (`shouldBe` ["foo_get_name_size: size_t is platform-dependent; use uint32_t"])

    it "finds a callback registration not taking the expected callback parameter" $
        fooWith [("foo_peer_status_cb *_Nullable callback);", "foo_peer_status_cb *_Nullable handler);")]
            >>= (`shouldBe` ["foo_callback_peer_status: callback registration must take foo_peer_status_cb *callback"])

    it "finds a callback with parameters not matching the event fields" $
        fooWith [("Foo_Peer_Number peer_number, Foo_Connection connection,\n", "Foo_Peer_Number peer_number, Foo_Connection status,\n")]
            >>= (`shouldBe` ["foo_peer_status_cb: parameters must match event fields: peer_number, connection"])

    it "treats a callback array and uint32_t length as one event field" $ do
        header <- edited "foo.h" [("Foo_Connection connection,\n", "Foo_Connection connection, const uint8_t note[_Nullable], uint32_t length,\n")] foo
        event <- edited "foo_event.h" oldEventShape fooEvent
        problemsIn [("foo.h", header), ("foo_event.h", event)] [] >>= (`shouldBe` [])

    it "treats an ID key on an event as a regular event field" $ do
        header <- edited "foo.h"
            [ ( "bool foo_peer_exists(const Foo *_Nonnull foo, Foo_Peer_Number peer_number);\n"
              , "bool foo_peer_exists(const Foo *_Nonnull foo, Foo_Peer_Number peer_number);\n\n"
                <> "typedef enum Foo_Err_Peer_Get_Id {\n    FOO_ERR_PEER_GET_ID_OK,\n    FOO_ERR_PEER_GET_ID_PEER_NOT_FOUND,\n} Foo_Err_Peer_Get_Id;\n\n"
                <> "const char *_Nonnull foo_err_peer_get_id_to_string(Foo_Err_Peer_Get_Id value);\n\n"
                <> "bool foo_peer_get_id(const Foo *_Nonnull foo, Foo_Peer_Number peer_number, Foo_Key _Nonnull id,\n"
                <> "                     Foo_Err_Peer_Get_Id *_Nullable error);\n")
            ] foo
        event <- edited "foo_event.h"
            [ ( "Foo_Connection foo_event_peer_status_get_connection("
              , "const uint8_t *_Nonnull foo_event_peer_status_get_peer_id(\n    const Foo_Event_Peer_Status *_Nonnull peer_status);\n"
                <> "Foo_Connection foo_event_peer_status_get_connection(")
            ] fooEvent
        problemsIn [("foo.h", header), ("foo_event.h", event)] [] >>= (`shouldBe` [])

    it "prefers the key recorded by an event over a lookup key" $ do
        header <- edited "foo.h"
            [ ( "bool foo_peer_exists(const Foo *_Nonnull foo, Foo_Peer_Number peer_number);\n"
              , "bool foo_peer_exists(const Foo *_Nonnull foo, Foo_Peer_Number peer_number);\n\n"
                <> "typedef enum Foo_Err_Peer_Get {\n    FOO_ERR_PEER_GET_OK,\n    FOO_ERR_PEER_GET_PEER_NOT_FOUND,\n} Foo_Err_Peer_Get;\n\n"
                <> "const char *_Nonnull foo_err_peer_get_to_string(Foo_Err_Peer_Get value);\n\n"
                <> "bool foo_peer_get_id(const Foo *_Nonnull foo, Foo_Peer_Number peer_number, Foo_Key _Nonnull id,\n"
                <> "                     Foo_Err_Peer_Get *_Nullable error);\n\n"
                <> "Foo_Peer_Number foo_peer_by_id(const Foo *_Nonnull foo, const Foo_Key _Nonnull id, Foo_Err_Peer_Get *_Nullable error);\n\n"
                <> "typedef uint64_t Foo_Peer_Serial;\n\n"
                <> "Foo_Peer_Serial foo_peer_get_serial(const Foo *_Nonnull foo, Foo_Peer_Number peer_number,\n"
                <> "                                    Foo_Err_Peer_Get *_Nullable error);\n")
            ] foo
        event <- edited "foo_event.h"
            [ ( "Foo_Connection foo_event_peer_status_get_connection("
              , "uint64_t foo_event_peer_status_get_peer_serial(\n    const Foo_Event_Peer_Status *_Nonnull peer_status);\n"
                <> "Foo_Connection foo_event_peer_status_get_connection(")
            ] fooEvent
        problemsIn [("foo.h", header), ("foo_event.h", event)] [] >>= (`shouldBe` [])

    it "finds an event missing a matching callback" $
        fooWith [("typedef void foo_peer_typing_cb(Foo *_Nonnull foo, Foo_Peer_Number peer_number, bool typing, void *_Nullable user_data);\n\n"
                  <> "void foo_callback_peer_typing(Foo *_Nonnull foo, foo_peer_typing_cb *_Nullable callback);\n", "")]
            >>= (`shouldBe` ["foo_event_get_peer_typing: event is missing matching callback foo_peer_typing_cb"])

    it "finds an event missing from a set of registrations" $
        fooWith [("void foo_callback_peer_typing(", "void foo_set_peer_typing(")]
            >>= (`shouldBe` ["foo_event_get_peer_typing: event is missing registration function foo_callback_peer_typing"])

    it "finds an output array in a legacy header without a size" $
        oldWith [("size_t tox_get_name_size(const Tox *_Nonnull tox);", "size_t tox_name_length(const Tox *_Nonnull tox);")]
            >>= (`shouldBe` ["tox_get_name: array name needs a following length parameter or tox_get_name_size"])

    it "finds a size getter missing a matching getter" $
        oldWith [("void tox_get_name(", "void tox_get_nick(")]
            >>= (`shouldBe`
                [ "tox_get_name_size: size getter is missing matching getter tox_get_name"
                , "tox_get_nick: array name needs a following length parameter or tox_get_nick_size"
                ])

    it "finds a constructor missing a destructor" $
        fooWith [("void foo_kill(Foo *_Nullable foo);", "void foo_end(Foo *_Nullable foo);")]
            >>= (`shouldBe` ["foo_new: constructor is missing destructor foo_kill or foo_free"])
