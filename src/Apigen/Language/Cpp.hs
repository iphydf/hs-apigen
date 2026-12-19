{-# LANGUAGE OverloadedStrings #-}
-- | C++ bindings for cpp-toxcore-c (root handle class, events, and C API
-- types).
module Apigen.Language.Cpp
    ( generate
    ) where

import qualified Apigen.Knowledge            as K
import           Apigen.Language.Cpp.Crypto  (cryptoFiles)
import           Apigen.Language.Cpp.Enums   (enumFiles, errorFiles, idsHeader)
import           Apigen.Language.Cpp.Events  (allEvents, eventsHeader,
                                              eventsSource)
import           Apigen.Language.Cpp.Lib
import           Apigen.Language.Cpp.Methods (libraryHeader, libraryMethods,
                                              librarySource, rootHeader,
                                              rootMethods, rootSource)
import           Apigen.Language.Cpp.Options (optionsFiles)
import           Apigen.Language.Cpp.Text
import           Apigen.Parser.Docs          (Docs (..))
import           Apigen.Semantic
import qualified Data.Map.Strict             as Map
import           Data.Text                   (Text)
import qualified Data.Text                   as Text

generate :: Docs -> SemanticModel -> [(FilePath, Text)]
generate docs model =
    errorFiles memberDoc model
    ++ enumFiles memberDoc model
    ++ [ (generatedHeader l "ids.hpp", idsHeader model)
       , (generatedHeader l (Text.unpack (rootVar l) <> ".hpp"), rootHeader l doc ms)
       , ("src/generated/" <> Text.unpack (rootVar l) <> ".cpp", rootSource l ms)
       ]
    ++ [ file | not (null avMs), file <-
           [ (generatedHeader l (Text.unpack (avVar l) <> ".hpp"), libraryHeader l doc avMs)
           , ("src/generated/" <> Text.unpack (avVar l) <> ".cpp", librarySource l avMs) ] ]
    ++ [ (generatedHeader l "events.hpp", eventsHeader l evs)
       , ("src/generated/events.cpp", eventsSource model evs)
       , ("src/generated/convert.hpp", convertHeader l)
       , ("src/generated/c_values.hpp", cValuesHeader l)
       ]
    ++ optionsFiles optionDoc model
    ++ cryptoFiles doc model
  where
    l = lib model
    ms = rootMethods model
    avMs = libraryMethods model
    evs = allEvents doc model
    doc fn = Map.lookup fn (funcDocs docs)
    memberDoc enum member = Map.lookup (enum, member) (enumMemberDocs docs)
    optionDoc member = do
        settings : _ <- Just (K.handlesOfKind model SettingsHandle)
        Map.lookup (cName settings, member) (structMemberDocs docs)

-- | Generate the header declaring helpers that hand-written classes call.
convertHeader :: Lib -> Text
convertHeader l = header l
    [ "core.hpp", own l "generated/events.hpp", own l "generated/options.hpp"
    , eventsInclude l, optionsInclude l, "<vector>" ]
    $ namespaced l
    $ docBlock (Just "@brief Applies `options` to `c` and returns whether there was enough memory.\nC keeps pointers into `options`, so `options` must outlive the use of `c`.")
    ++ [ "bool apply_options(const Options& options, " <> optionsType l <> "* _Nonnull c);", "" ]
    ++ docBlock (Just "@brief Appends the events from an iteration.")
    ++ [ "void append_events(std::vector<Event>& out, const " <> eventsType l <> "* _Nonnull events);", "" ]
    ++ docBlock (Just ("@brief Records " <> rootType l <> " " <> callbackWord l <> " messages as events on `core`."))
    ++ [ "void set_" <> callbackWord l <> "_callback(" <> optionsType l <> "* _Nonnull options, detail::Core& core);", "" ]

cValuesHeader :: Lib -> Text
cValuesHeader l = header l ["<algorithm>", "<cstddef>", "<cstdint>", "<span>", "<string>", "<utility>", "<vector>"]
    [ "namespace " <> libNamespace l <> "::c {"
    , ""
    , "/** @brief Builds a call result from a C error that is `ok` on success. */"
    , "template <typename R, typename CError, typename... Value>"
    , "R result(CError err, CError ok, Value&&... value)"
    , "{"
    , "    if (err != ok) {"
    , "        return R::err(static_cast<R::error_type>(err));"
    , "    }"
    , "    return R::ok(std::forward<Value>(value)...);"
    , "}"
    , ""
    , "/** @brief Converts C integer values to typed IDs. */"
    , "template <typename Id>"
    , "std::vector<Id> ids(const std::vector<typename Id::underlying_type>& values)"
    , "{"
    , "    std::vector<Id> result;"
    , "    result.reserve(values.size());"
    , "    for (const auto value : values) {"
    , "        result.push_back(Id{value});"
    , "    }"
    , "    return result;"
    , "}"
    , ""
    , "/**"
    , " * @brief Computes the count for a C array of `count * per` values (e.g."
    , " * `pcm[sample_count * channels]`). Returns 0 when `per` is 0."
    , " */"
    , "template <typename T>"
    , "size_t count_of(std::span<const T> values, size_t per)"
    , "{"
    , "    return per == 0 ? 0 : values.size() / per;"
    , "}"
    , ""
    , "/** @brief Copies bytes from C (may be NULL when empty). */"
    , "inline std::vector<uint8_t> bytes(const uint8_t* _Nullable data, size_t length)"
    , "{"
    , "    if (data == nullptr) {"
    , "        return {};"
    , "    }"
    , "    return {data, data + length};"
    , "}"
    , ""
    , "/** @brief Copies a fixed-size byte array from C. */"
    , "template <typename Array>"
    , "Array array(const uint8_t* _Nonnull data)"
    , "{"
    , "    Array array{};"
    , "    std::copy_n(data, array.data.size(), array.data.begin());"
    , "    return array;"
    , "}"
    , ""
    , "/** @brief Copies a string from C (may be NULL when absent). */"
    , "inline std::string string(const char* _Nullable s)"
    , "{"
    , "    return s != nullptr ? s : \"\";"
    , "}"
    , ""
    , "} // namespace " <> libNamespace l <> "::c"
    ]
