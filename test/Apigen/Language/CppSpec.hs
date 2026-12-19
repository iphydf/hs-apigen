{-# LANGUAGE OverloadedStrings #-}
module Apigen.Language.CppSpec where

import           Test.Hspec                (Spec, describe, it, shouldBe,
                                            shouldSatisfy)

import           Apigen.Language.Cpp       (generate)
import           Apigen.Language.Cpp.Names (enumTypeName, functionWords)
import           Apigen.Language.Cpp.Text  (sizeExpr)
import           Apigen.Parser             (parseModel)
import           Apigen.Parser.Docs        (extractDocs)
import qualified Apigen.Parser.Semantic    as Semantic
import           Apigen.SizeExpr           (parseSizeExpr)
import           Data.Text                 (Text)
import qualified Data.Text                 as Text
import           Language.Cimple.IO        (parseText)

-- | The library prefixes used in tox.h and toxav.h.
nss :: [Text]
nss = ["tox", "toxav"]

-- | Generate C++ files indexed by path.
generated :: [Text] -> IO [(FilePath, Text)]
generated code = case parseText (Text.unlines code) of
    Left err -> fail err
    Right nodes ->
        let tu = ("tox/tox.h", nodes)
        in return (generate (extractDocs [tu]) (Semantic.toSemantic False (parseModel [tu])))

shouldContain :: [(FilePath, Text)] -> (FilePath, [Text]) -> IO ()
shouldContain files (path, block) =
    lookup path files `shouldSatisfy` maybe False (Text.isInfixOf (Text.intercalate "\n" block))

header :: [Text]
header =
    [ "typedef struct Tox Tox;"
    , "typedef uint32_t Tox_Friend_Number;"
    , "typedef enum Tox_Err_Friend_Query {"
    , "    TOX_ERR_FRIEND_QUERY_OK,"
    , "    TOX_ERR_FRIEND_QUERY_NULL,"
    , "    TOX_ERR_FRIEND_QUERY_FRIEND_NOT_FOUND,"
    , "} Tox_Err_Friend_Query;"
    , "/**"
    , " * Return the length of the friend's name."
    , " */"
    , "size_t tox_friend_get_name_size(const Tox *tox, Tox_Friend_Number friend_number, Tox_Err_Friend_Query *error);"
    , "/**"
    , " * Write the name of the friend designated by the given friend number to a byte array."
    , " */"
    , "bool tox_friend_get_name(const Tox *tox, Tox_Friend_Number friend_number, uint8_t name[], Tox_Err_Friend_Query *error);"
    ]

-- | A function returning bytes that contain the secret key.
savedata :: [Text]
savedata =
    [ "typedef struct Tox Tox;"
    , "size_t tox_get_savedata_size(const Tox *tox);"
    , "void tox_get_savedata(const Tox *tox, uint8_t savedata[]);"
    ]

-- | Sample Tox header with a secondary library accepting samples and frames.
av :: [Text]
av =
    [ "typedef struct Tox Tox;"
    , "typedef uint32_t Tox_Friend_Number;"
    , "typedef enum Tox_Err_New {"
    , "    TOX_ERR_NEW_OK,"
    , "    TOX_ERR_NEW_NULL,"
    , "} Tox_Err_New;"
    , "Tox *tox_new(Tox_Err_New *error);"
    , "void tox_kill(Tox *tox);"
    , "uint32_t tox_self_get_nospam(const Tox *tox);"
    , "typedef struct ToxAV ToxAV;"
    , "typedef uint8_t Toxav_Channels;"
    , "typedef uint16_t Toxav_Width;"
    , "typedef enum Toxav_Err_New {"
    , "    TOXAV_ERR_NEW_OK,"
    , "    TOXAV_ERR_NEW_NULL,"
    , "} Toxav_Err_New;"
    , "typedef enum Toxav_Err_Send_Frame {"
    , "    TOXAV_ERR_SEND_FRAME_OK,"
    , "    TOXAV_ERR_SEND_FRAME_NULL,"
    , "} Toxav_Err_Send_Frame;"
    , "ToxAV *toxav_new(Tox *tox, Toxav_Err_New *error);"
    , "void toxav_kill(ToxAV *av);"
    , "bool toxav_audio_send_frame(ToxAV *av, Tox_Friend_Number friend_number, const int16_t pcm[/*! sample_count * channels */], size_t sample_count, Toxav_Channels channels, Toxav_Err_Send_Frame *error);"
    , "bool toxav_video_send_frame(ToxAV *av, Tox_Friend_Number friend_number, Toxav_Width width, const uint8_t y[/*! width * width */], Toxav_Err_Send_Frame *error);"
    ]

spec :: Spec
spec = do
    describe "generate" $ do
        it "gives error enums their C values without OK" $ do
            files <- generated header
            files `shouldContain` ("include/tox/generated/errors.hpp",
                [ "enum class FriendQueryError"
                , "{"
                , "    Null = 1,"
                , "    FriendNotFound = 2,"
                , "};"
                ])

        it "queries the buffer size and only allocates when there is no error" $ do
            files <- generated header
            files `shouldContain` ("src/generated/tox.cpp",
                [ "Result<std::vector<uint8_t>, FriendQueryError> Tox::friend_get_name(FriendNumber friend_number) const"
                , "{"
                , "    const detail::Use use(core_.get());"
                , "    Tox_Err_Friend_Query err = TOX_ERR_FRIEND_QUERY_OK;"
                , "    const size_t name_size = tox_friend_get_name_size(use.tox(), friend_number.value, &err);"
                , "    std::vector<uint8_t> name(err == TOX_ERR_FRIEND_QUERY_OK ? name_size : 0);"
                , "    if (err == TOX_ERR_FRIEND_QUERY_OK && name_size != 0) {"
                , "        tox_friend_get_name(use.tox(), friend_number.value, name.data(), &err);"
                , "    }"
                , "    return c::result<Result<std::vector<uint8_t>, FriendQueryError>>(err, TOX_ERR_FRIEND_QUERY_OK, std::move(name));"
                , "}"
                ])

        it "keeps the C method name and marks it const for a const handle" $ do
            files <- generated header
            files `shouldContain` ("include/tox/generated/tox.hpp",
                [ "    /**"
                , "     * @brief Write the name of the friend designated by the given friend number to a byte array."
                , "     */"
                , "    Result<std::vector<uint8_t>, FriendQueryError> friend_get_name(FriendNumber friend_number) const;"
                ])

        it "takes samples as a span and computes the count" $ do
            files <- generated av
            files `shouldContain` ("src/generated/av.cpp",
                [ "Result<void, AvSendFrameError> AvFunctions::audio_send_frame(FriendNumber friend_number, std::span<const int16_t> pcm, AvChannels channels)"
                , "{"
                , "    const detail::Use use(core_.get());"
                , "    Toxav_Err_Send_Frame err = TOXAV_ERR_SEND_FRAME_OK;"
                , "    toxav_audio_send_frame(use.av(), friend_number.value, pcm.data(), c::count_of(pcm, channels.value), channels.value, &err);"
                ])

        it "checks span sizes before calling into C" $ do
            files <- generated av
            files `shouldContain` ("src/generated/av.cpp",
                [ "    if (y.size() < size_t{width.value} * size_t{width.value})"
                , "    {"
                , "        detail::panic(\"video_send_frame: y is shorter than width * width\");"
                , "    }"
                , "    const detail::Use use(core_.get());"
                ])

        it "stores save data in SecretBytes" $ do
            files <- generated savedata
            files `shouldContain` ("src/generated/tox.cpp",
                [ "SecretBytes Tox::get_savedata() const"
                , "{"
                , "    const detail::Use use(core_.get());"
                , "    SecretBytes savedata(tox_get_savedata_size(use.tox()));"
                , "    tox_get_savedata(use.tox(), savedata.data());"
                , "    return savedata;"
                , "}"
                ])

    describe "functionWords" $
        it "keeps function words in C order without the library prefix" $ do
            functionWords nss "tox_friend_get_name" `shouldBe` ["friend", "get", "name"]
            functionWords nss "tox_group_invite_accept" `shouldBe` ["group", "invite", "accept"]
            functionWords nss "toxav_audio_send_frame" `shouldBe` ["audio", "send", "frame"]

    describe "enumTypeName" $
        it "prefixes toxav enums with Av and leaves toxcore enums unprefixed" $ do
            enumTypeName nss "Tox_Err_New" `shouldBe` "NewError"
            enumTypeName nss "Toxav_Err_New" `shouldBe` "AvNewError"
            enumTypeName nss "Toxav_Call_Control" `shouldBe` "AvCallControl"
            enumTypeName nss "Av_Err_Call" `shouldBe` "AvCallError"

    describe "sizeExpr" $
        it "prevents a size from wrapping below zero" $
            fmap (sizeExpr (\v -> if v == "ciphertext_len" then "ciphertext.size()" else v))
                (parseSizeExpr "ciphertext_len - TOX_PASS_ENCRYPTION_EXTRA_LENGTH")
                `shouldBe` Just "ciphertext.size() < TOX_PASS_ENCRYPTION_EXTRA_LENGTH ? 0 : ciphertext.size() - TOX_PASS_ENCRYPTION_EXTRA_LENGTH"
