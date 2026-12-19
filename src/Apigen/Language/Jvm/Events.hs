{-# LANGUAGE OverloadedStrings #-}
-- | Generate C-to-Kotlin event marshalling. C++ callbacks append events to a
-- byte buffer and Kotlin decodes them into a sealed interface per subsystem. A
-- shared wire-format description drives both sides.
module Apigen.Language.Jvm.Events (generate) where

import           Apigen.Language.Jvm.Kdoc          (renderMemberKdoc,
                                                    transformKdoc)
import           Apigen.Language.Jvm.Kotlin.Common (camelCase, jvmBits,
                                                    kotlinNameOf, kotlinSource,
                                                    pascalCase, renderType,
                                                    typeImports)
import           Apigen.Language.Jvm.Model         (OptionEvent (..),
                                                    Subsystem (..), classPrefix,
                                                    isShortList, jvmName,
                                                    jvmSource, optionEvents,
                                                    subsystems)
import           Apigen.Model                      (arrayTypeOf, findEnum,
                                                    findResource, idModel)
import           Apigen.Parser.Docs                (Docs (..))
import           Apigen.Semantic                   (SCallbackTypeModel (..),
                                                    SEnumModel (..),
                                                    SEvent (..),
                                                    SIdTypeModel (..),
                                                    SParameter (..),
                                                    SResource (..),
                                                    SResourceKind (..),
                                                    SType (..),
                                                    SemanticModel (..))
import           Apigen.SizeExpr                   (SizeExpr (..),
                                                    renderSizeExpr)
import           Data.List                         (find, nub, sort, sortOn)
import qualified Data.List                         as List
import qualified Data.Map.Strict                   as Map
import           Data.Text                         (Text)
import qualified Data.Text                         as Text

generate :: Docs -> SemanticModel -> [(FilePath, Text)]
generate docs model = concat
    [ [ eventsFile docs model s evs, readerFile model s evs, writerFile model s evs ]
    | s <- subsystems model, subKind s `elem` [RootHandle, LibraryHandle]
    , let evs = eventsOf model s
    ]

data Event = Event
    { evEvent    :: SEvent
    , evCallback :: SCallbackTypeModel
    }

-- | Sort events by name to assign wire tags. Some of them are set through the
-- settings.
eventsOf :: SemanticModel -> Subsystem -> [Event]
eventsOf model s = sortOn (eventName . evEvent)
    [ Event e cb
    | e <- events (subHandle s) ++ map optEvent (optionEvents model (subHandle s))
    , Just cb <- [find ((== cCallback e) . cbCName) (callbacks model)]
    ]

params :: Event -> [SParameter]
params = eventParams . evEvent

className :: Event -> Text
className = pascalCase . eventName . evEvent

eventInterface :: Subsystem -> Text
eventInterface s = subClass s <> "Event"

readerObject :: Subsystem -> Text
readerObject s = subClass s <> "EventReader"

--------------------------------------------------------------------------------
-- The wire
--------------------------------------------------------------------------------

-- | Wire format in native byte order (the buffer never leaves the process).
data Wire
    = WBool   -- ^ One byte.
    | WInt    -- ^ 4 bytes: numbers up to 32 bits, IDs, and enums (C value).
    | WLong   -- ^ 8 bytes.
    | WBytes  -- ^ A 4-byte length, then the bytes.
    | WString -- ^ As 'WBytes', from a NUL-terminated C string.
    | WShorts -- ^ A 4-byte count, then the shorts.

wire :: SType -> Wire
wire ty = case ty of
    SScalar _ b     -> wire b
    SBool           -> WBool
    SInt n          -> number n
    SUInt n         -> number n
    SSizeT          -> WLong
    SEnum _         -> WInt
    SResourceId _   -> WInt
    SBytes          -> WBytes
    SString         -> WString
    SFixedBytes _ _ -> WBytes
    _ | isShortList ty -> WShorts
    _ -> error ("Apigen.Language.Jvm.Events: no wire form for " <> show ty)
  where
    number n = if jvmBits n == 64 then WLong else WInt

--------------------------------------------------------------------------------
-- Kotlin: the events
--------------------------------------------------------------------------------

eventsFile :: Docs -> SemanticModel -> Subsystem -> [Event] -> (FilePath, Text)
eventsFile docs model s evs = (kotlinSource model (subWord s) name, body)
  where
    name = eventInterface s
    body = Text.unlines $
        [ "package " <> jvmName model (subWord s)
        , ""
        ]
        ++ imports model (concatMap params evs)
        ++ [ "/** An event from [" <> subClass s <> ".iterate]. */"
           , "sealed interface " <> name <> " {"
           ]
        ++ List.intercalate [""] (map eventClass evs)
        ++ ["}"]

    eventClass ev = kdoc ev ++ case params ev of
        [] -> ["    data object " <> className ev <> " : " <> name]
        ps ->
            ["    class " <> className ev <> "("]
            ++ [ "        val " <> camelCase (paramName p) <> ": " <> renderType model (paramType p) <> "," | p <- ps ]
            ++ ["    ) : " <> name]

    -- Convert callback Doxygen parameter tags to property tags. We drop tags
    -- for parameters the event doesn't carry (like user data).
    kdoc ev = maybe [] (renderMemberKdoc 4 . Text.replace "@param " "@property " . transformKdoc model . dropOthers ev)
        (Map.lookup (cbCName (evCallback ev)) (funcDocs docs))
    dropOthers ev = Text.intercalate "\n" . go True . Text.splitOn "\n"
      where
        -- Text up to the next tag or blank line continues a tag.
        go _ [] = []
        go keep (l : ls)
            | "@" `Text.isPrefixOf` Text.stripStart l = let k = carried l in [ l | k ] ++ go k ls
            | Text.null (Text.strip l) = l : go True ls
            | otherwise = [ l | keep ] ++ go keep ls
        carried l = case Text.words l of
            "@param" : n : _ -> n `elem` map paramName (params ev)
            _                -> True

imports :: SemanticModel -> [SParameter] -> [Text]
imports model ps = case sort (nub (concatMap (typeImports model . paramType) ps)) of
    []   -> []
    imps -> map ("import " <>) imps ++ [""]

--------------------------------------------------------------------------------
-- Kotlin: reading them
--------------------------------------------------------------------------------

readerFile :: SemanticModel -> Subsystem -> [Event] -> (FilePath, Text)
readerFile model s evs = (jvmSource model "java" "impl.jni" (readerObject s <> ".kt"), body)
  where
    iface = eventInterface s
    types = map paramType (concatMap params evs)
    body = Text.unlines $
        [ "package " <> jvmName model "impl.jni"
        , ""
        ]
        ++ map ("import " <>) (sort (nub (jvmName model (subWord s <> "." <> iface)
            : concatMap (typeImports model) types
            ++ ["java.nio.ByteBuffer", "java.nio.ByteOrder"])))
        ++ [ ""
           , "/** Reads events written by the C++ callbacks (tag followed by fields). */"
           , "internal object " <> readerObject s <> " {"
           , "    fun read(bytes: ByteArray?): List<" <> iface <> "> {"
           , "        if (bytes == null) return emptyList()"
           , "        val buf = ByteBuffer.wrap(bytes).order(ByteOrder.nativeOrder())"
           , "        return buildList {"
           , "            while (buf.hasRemaining()) add(event(buf))"
           , "        }"
           , "    }"
           , ""
           , "    private fun event(buf: ByteBuffer): " <> iface <> " ="
           , "        when (val tag = buf.get().toInt()) {"
           ]
        ++ List.intercalate [""] (zipWith branch [0 :: Int ..] evs
            ++ [[ "            else -> {", "                error(\"Unknown event $tag\")", "            }" ]])
        ++ [ "        }"
           , "}"
           ]
        ++ helpers

    branch tag ev =
        [ "            " <> tshow tag <> " -> {" ]
        ++ call 16 (iface <> "." <> className ev) (map (readValue model . paramType) (params ev))
        ++ [ "            }" ]

    helpers = concat
        [ [ "", "private fun ByteBuffer.bool(): Boolean = get() != 0.toByte()" ] | any (isWire WBool) types ]
        ++ concat [ [ "", "private fun ByteBuffer.bytes(): ByteArray = ByteArray(int).also(this::get)" ] | any (isWire WBytes) types || any (isWire WString) types ]
        ++ concat [ [ "", "private fun ByteBuffer.shorts(): ShortArray = ShortArray(int) { short }" ] | any (isWire WShorts) types ]
        ++ concat [ [ ""
                    , "// A newer C library can send values we don't know."
                    , "private fun <T> List<T>.atOrFirst(index: Int): T = getOrNull(index) ?: first()"
                    ] | any isEnum types ]

    isWire w t = case (w, wire t) of
        (WBool, WBool)     -> True
        (WBytes, WBytes)   -> True
        (WString, WString) -> True
        (WShorts, WShorts) -> True
        _                  -> False
    isEnum t = case t of
        SEnum _ -> True
        _       -> False

-- | Format a call on a single line if it fits within 140 columns, otherwise
-- split arguments across lines.
call :: Int -> Text -> [Text] -> [Text]
call col f args
    | Text.length one <= 140 = [one]
    | otherwise = [indent <> f <> "("] ++ [ indent <> "    " <> a <> "," | a <- args ] ++ [indent <> ")"]
  where
    indent = Text.replicate col " "
    one = indent <> f <> "(" <> Text.intercalate ", " args <> ")"

readValue :: SemanticModel -> SType -> Text
readValue model ty = case ty of
    SScalar n b     -> kotlinNameOf model n <> "(" <> readValue model b <> ")"
    SResourceId n   -> kotlinNameOf model n <> "(buf.int)"
    SEnum n         -> kotlinNameOf model n <> ".entries.atOrFirst(buf.int)"
    SFixedBytes s _ | Just t <- arrayTypeOf model s -> classPrefix model <> pascalCase t <> "(buf.bytes())"
    SInt 8          -> "buf.int.toByte()"
    SUInt 8         -> "buf.int.toByte()"
    _ -> case wire ty of
        WBool   -> "buf.bool()"
        WInt    -> "buf.int"
        WLong   -> "buf.long"
        WBytes  -> "buf.bytes()"
        WString -> "buf.bytes().decodeToString()"
        WShorts -> "buf.shorts()"

--------------------------------------------------------------------------------
-- C++: writing them
--------------------------------------------------------------------------------

writerFile :: SemanticModel -> Subsystem -> [Event] -> (FilePath, Text)
writerFile model s evs = ("lib/src/main/cpp/" <> Text.unpack (subClass s) <> "/generated/events.h", body)
  where
    handle = cName (subHandle s) <> " *"
    -- We set these in the options, not here.
    fromSettings = map (eventRegistrar . optEvent) (optionEvents model (subHandle s))
    registered = [ ev | ev <- evs, eventRegistrar (evEvent ev) `notElem` fromSettings ]
    withUserData = any (eventHasUserData . evEvent) registered
    body = Text.unlines $
        concat (zipWith (trampoline model) [0 :: Int ..] evs)
        ++ [ "static void"
           , "register_callbacks (" <> handle <> "self" <> (if withUserData then ", EventWriter *events" else "") <> ")"
           , "{"
           ]
        ++ [ "  " <> eventRegistrar (evEvent ev) <> " (self, " <> callbackName ev
                <> (if eventHasUserData (evEvent ev) then ", events" else "") <> ");"
           | ev <- registered ]
        ++ [ "}" ]

callbackName :: Event -> Text
callbackName ev = "on_" <> eventName (evEvent ev)

-- | Emit a callback with the exact C signature for direct registration.
trampoline :: SemanticModel -> Int -> Event -> [Text]
trampoline model tag ev =
    [ "static void"
    , callbackName ev <> " (" <> Text.intercalate ", " (concat (zipWith cParam [0 :: Int ..] (cbParams (evCallback ev)))) <> ")"
    , "{"
    , "  auto event = static_cast<EventWriter *> (user_data)->event (" <> tshow tag <> ");"
    ]
    ++ [ "  event." <> write p <> ";" | p <- params ev ]
    ++ [ "}"
       , ""
       ]
  where
    cParam i p = case paramType p of
        SHandle "void" -> ["void *user_data"]
        -- Omit the unused library handle parameter name.
        SHandle h | i == 0 -> [maybe h cName (findResource model h) <> " *"]
        SBytes -> ["uint8_t const *" <> paramName p, "size_t " <> paramName p <> "_length"]
        t -> let c = cType model t in [c <> (if "*" `Text.isSuffixOf` c then "" else " ") <> paramName p]

    write p = let n = paramName p in case wire (paramType p) of
        WBool   -> "b (" <> n <> ")"
        WInt    -> "i32 (" <> n <> ")"
        WLong   -> "i64 (" <> n <> ")"
        WBytes  -> "bytes (" <> n <> ", " <> size p <> ")"
        WString -> "string (" <> n <> ")"
        WShorts -> "shorts (" <> n <> ", " <> size p <> ")"

    size p = case paramType p of
        SFixedBytes e _  -> cSize e
        SFixedList _ e _ -> cSize e
        _                -> paramName p <> "_length"

-- | Render a size expression with polymorphic @max@ and @abs@ helpers.
cSize :: SizeExpr -> Text
cSize = renderSizeExpr . go
  where
    go e = case e of
        SizeCall f as -> SizeCall ("size_expr::" <> f) (map go as)
        SizeOp o a b  -> SizeOp o (go a) (go b)
        _             -> e

cType :: SemanticModel -> SType -> Text
cType model t = case t of
    SScalar _ b      -> cType model b
    SBool            -> "bool"
    SInt n           -> "int" <> tshow n <> "_t"
    SUInt n          -> "uint" <> tshow n <> "_t"
    SSizeT           -> "size_t"
    SEnum e          -> maybe e enumName (findEnum model e)
    SResourceId i    -> maybe i idCName (idModel model i)
    SFixedBytes _ _  -> "uint8_t const *"
    SString          -> "char const *"
    SFixedList e _ _ -> cType model e <> " const *"
    _                -> error ("Apigen.Language.Jvm.Events: no C type for " <> show t)

tshow :: Show a => a -> Text
tshow = Text.pack . show
