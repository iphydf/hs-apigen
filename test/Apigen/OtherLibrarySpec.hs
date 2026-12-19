{-# LANGUAGE OverloadedStrings #-}
-- | Run "Apigen.OtherLibrary" through every backend to catch any Tox-specific
-- knowledge leaking into generated output.
module Apigen.OtherLibrarySpec (spec) where

import qualified Apigen.Language.C       as C
import qualified Apigen.Language.Cpp     as Cpp
import qualified Apigen.Language.Dart    as Dart
import qualified Apigen.Language.Go      as Go
import qualified Apigen.Language.Haskell as Haskell
import qualified Apigen.Language.Js      as Js
import qualified Apigen.Language.Jvm     as Jvm
import qualified Apigen.Language.Python  as Python
import qualified Apigen.Language.Rust    as Rust
import           Apigen.Lowering         (LowArg (..), Lowered (..),
                                          SizeCheck (..), lower)
import           Apigen.OtherLibrary     (model, modelWithContext)
import           Apigen.Parser.Docs      (emptyDocs)
import           Apigen.Semantic         (SCallbackTypeModel (..),
                                          SContext (..), SMethod (..),
                                          SParameter (..), SResource (..),
                                          SType (..), SemanticModel (..))
import qualified Apigen.Semantic         as Semantic
import           Apigen.Types            (Constness (..))
import           Control.Exception       (evaluate)
import           Data.Char               (isAlphaNum)
import           Data.List               (isSuffixOf, nub, sort, (\\))
import qualified Data.Text               as Text
import           Test.Hspec

spec :: Spec
spec = describe "a non-Tox library" $ do
    let check name gen = it ("doesn't mention Tox in " <> name) $ do
            files <- gen <$> model
            out <- evaluate (Text.concat (concatMap (\(f, t) -> [Text.pack f, t]) files))
            [ (f, l) | (f, t) <- files, l <- Text.pack f : Text.lines t, "tox" `Text.isInfixOf` Text.toLower l ] `shouldBe` []
            Text.length out `shouldSatisfy` (> 0)
    check "C" (\m -> [("foo.h", C.generate m)])
    check "C++" (Cpp.generate emptyDocs)
    check "Dart" Dart.generate
    check "Go" (Go.generate emptyDocs)
    check "Haskell" (Haskell.generate emptyDocs)
    check "JavaScript" (Js.generate emptyDocs)
    check "the JVM" (Jvm.generate emptyDocs)
    check "Python" Python.generate
    check "Rust" (Rust.generate (Rust.Options False))

    -- The binding enables locking before creating the instance. Raw C function
    -- declarations still mention the option.
    describe "C locking" $ do
        let locking name gen expected = it ("is always enabled and not exposed in " <> name) $ do
                files <- gen <$> model
                [ (f, Text.strip l) | (f, t) <- files, l <- Text.lines t
                                    , "thread_safety" `Text.isInfixOf` Text.toLower l ]
                    `shouldBe` expected
        locking "C++" (Cpp.generate emptyDocs)
            [("src/generated/options.cpp", "foo_options_set_experimental_thread_safety(c, true);")]
        locking "Dart" Dart.generate
            [("foo_options.dart", "lib.ffi.foo_options_set_experimental_thread_safety(options, true);")]
        locking "Haskell" (Haskell.generate emptyDocs)
            [ ("FFI/Foo/Foo.hs", "foreign import capi \"foo/foo.h foo_options_get_experimental_thread_safety\" foo_options_get_experimental_thread_safety")
            , ("FFI/Foo/Foo.hs", "foreign import capi \"foo/foo.h foo_options_set_experimental_thread_safety\" foo_options_set_experimental_thread_safety")
            , ("Network/Foo/C/Options.hs", "Raw.foo_options_set_experimental_thread_safety ptr (fromBool True)")
            ]
        locking "the JVM" (Jvm.generate emptyDocs)
            [("lib/src/main/cpp/Foo/generated/options.h", "foo_options_set_experimental_thread_safety (opts, true);")]
        locking "Python" Python.generate
            [ ("foo/foo.pxd", "cdef bool foo_options_get_experimental_thread_safety(const Foo_Options* self) noexcept nogil")
            , ("foo/foo.pxd", "cdef void foo_options_set_experimental_thread_safety(Foo_Options* self, bool experimental_thread_safety) noexcept nogil")
            , ("foo/foo.pyx", "foo_options_set_experimental_thread_safety(options._ptr, True)")
            ]
        locking "Rust" (Rust.generate (Rust.Options False))
            [("foo.rs", "ffi::foo_options_set_experimental_thread_safety(options.ptr, true);")]

    -- C callbacks may run on background threads, so handlers only queue events
    -- for the main loop after C returns.
    it "only queues events in Python C callbacks" $ do
        files <- Python.generate <$> model
        let ls ext = [ Text.strip l | (f, t) <- files, ext `isSuffixOf` f, l <- Text.lines t ]
            externs = [ l | l <- ls ".pxd", "cdef " `Text.isPrefixOf` l, "foo_" `Text.isInfixOf` l ]
            handlers = [ l | l <- ls ".pyx", "cdef void handle_" `Text.isPrefixOf` l ]
        externs `shouldSatisfy` (\es -> not (null es) && all ("noexcept nogil" `Text.isSuffixOf`) es)
        handlers `shouldSatisfy` (\hs -> not (null hs) && all ("noexcept with gil:" `Text.isSuffixOf`) hs)
        length (filter ("._events.append(event)" `Text.isSuffixOf`) (ls ".pyx")) `shouldBe` length handlers
        [ f | (f, _) <- files, "events.py" `isSuffixOf` f ] `shouldBe` ["foo/events.py"]

    -- The loop, AV-like threads, and callers share a handle with events.
    it "calls C functions on a shared handle under its lock" $ do
        files <- Python.generate <$> model
        let pyx = [ Text.strip l | (f, t) <- files, "foo.pyx" `isSuffixOf` f, l <- Text.lines t ]
            count x = length (filter (== x) pyx)
        count "self._acquire()" `shouldSatisfy` (> 0)
        count "self._acquire()" `shouldBe` count "self._release()"

    -- Check the .pyi stub because type checkers read stubs, not extensions.
    it "derives a count from an array parameter, but not frame dimensions" $ do
        files <- Python.generate <$> model
        let pyi = [ Text.strip l | (f, t) <- files, ".pyi" `isSuffixOf` f, l <- Text.lines t ]
        filter ("def bar_send_" `Text.isPrefixOf`) pyi `shouldBe`
            [ "def bar_send_sound(self, bar_number: BarNumber, pcm: array[int], channels: int) -> bool: ..."
            , "def bar_send_frame(self, bar_number: BarNumber, data: bytes, width: int, height: int) -> bool: ..." ]

    it "names context units without the library prefix" $ do
        m <- modelWithContext
        [ paramType p | c <- contextCallbacks (Semantic.context m), cbCName c == "foo_bar_heavy_cb", p <- cbParams c, paramName p == "weight" ]
            `shouldBe` [SScalar "Weight" (SUInt 16)]

    it "uses the same unit type name in C++ events as elsewhere" $ do
        files <- Cpp.generate emptyDocs <$> model
        [ Text.strip l | (f, t) <- files, "events.hpp" `isSuffixOf` f, l <- Text.lines t, "weight;" `Text.isInfixOf` l ]
            `shouldBe` ["Weight weight;"]

    -- The C getter doesn't say how long the key is.
    it "uses the resource key type for event key fields" $ do
        files <- Haskell.generate emptyDocs <$> model
        [ Text.words l | (f, t) <- files, "Events.hs" `isSuffixOf` f, l <- Text.lines t, "BarKey " `Text.isInfixOf` l, "::" `Text.isInfixOf` l ]
            `shouldBe` [[",", "barNameBarKey", "::", "Key"]]

    -- Rust lengths are usize and C lengths may be uint32_t.
    it "converts array lengths to the C type in Rust" $ do
        files <- Rust.generate (Rust.Options False) <$> model
        [ "u32::try_from(note.len()).unwrap_or(u32::MAX)" `Text.isInfixOf` l
            | (_, t) <- files, l <- Text.lines t, "note.as_ptr()" `Text.isInfixOf` l ]
            `shouldBe` [True]

    -- A _NULL error with a single nullable pointer rejects NULL for that
    -- parameter.
    it "requires a pointer when NULL is only an error and keeps others optional" $ do
        files <- Python.generate <$> model
        let pyi = [ Text.strip l | (f, t) <- files, ".pyi" `isSuffixOf` f, l <- Text.lines t ]
            sig n = filter (("def " <> n <> "(") `Text.isPrefixOf`) pyi
        sig "bar_by_key" `shouldSatisfy` all ("key: bytes" `Text.isInfixOf`)
        sig "bar_set_key" `shouldSatisfy` all ("key: Optional[bytes]" `Text.isInfixOf`)
        map (const ()) (sig "bar_by_key" ++ sig "bar_set_key") `shouldBe` [(), ()]

    -- All backends must render the lowered model.
    it "lowers a derived count to LowCount and the corresponding array to GivesCount" $ do
        m <- model
        let lowered = [ lowArgs (lower m r me) | r <- resources m, me <- methods r, methodName me == "foo_bar_send_sound" ]
        lowered `shouldBe`
            [[LowObject 0 MutableThis, LowId 1, LowInput 0 GivesCount, LowCount 1 0 2, LowInput 2 Unsized]]

    -- Parent should be Event, not prefix-matching Event_Bar_Name.
    it "sets Event as the parent of an event named after another event" $ do
        m <- model
        [ parent r | r <- resources m, resourceName r == "Event_Bar_Name_Lock" ] `shouldBe` [Just "Event"]

    it "raises each error as a separate exception" $ do
        files <- Python.generate <$> model
        let pyi = [ Text.strip l | (f, t) <- files, ".pyi" `isSuffixOf` f, l <- Text.lines t ]
        filter ("BarAddError" `Text.isInfixOf`) pyi `shouldBe`
            ["class BarAddError(ApiException):", "code: BarAddError.Code"]

    it "doesn't repeat the word before a getter verb" $ do
        files <- Python.generate <$> model
        let pyi = [ Text.strip l | (f, t) <- files, ".pyi" `isSuffixOf` f, l <- Text.lines t ]
        filter ("bar_count" `Text.isInfixOf`) pyi `shouldBe` ["def bar_count(self) -> int: ..."]

    it "types a Python ID as a NewType in the stub" $ do
        files <- Python.generate <$> model
        let pyi = [ Text.strip l | (f, t) <- files, ".pyi" `isSuffixOf` f, l <- Text.lines t ]
        filter ("NewType(" `Text.isInfixOf`) pyi `shouldBe` ["BarNumber = NewType(\"BarNumber\", int)"]
        filter ("Foo_Bar_Number" `Text.isInfixOf`) pyi `shouldBe` []
        filter (" = ..." `Text.isSuffixOf`) pyi `shouldBe` []

    -- TypeScript doesn't check calls to C++. These four functions are written by
    -- hand.
    it "only calls functions in TypeScript that C++ binds" $ do
        files <- Js.generate emptyDocs <$> model
        let ls ext = [ l | (f, t) <- files, ext `isSuffixOf` f, l <- Text.lines t ]
            name = Text.takeWhile (\c -> isAlphaNum c || c == '_')
            called = [ name rest | l <- ls ".ts", (_, r) <- Text.breakOnAll "addon.foo_" l, Just rest <- [Text.stripPrefix "addon." r] ]
            binds = [ name rest | l <- ls ".cc", p <- ["bind<", "exists<\""], Just rest <- [Text.stripPrefix p (Text.strip l)] ]
        sort (nub called \\ binds) `shouldBe` ["foo_events_iterate", "foo_exists", "foo_kill", "foo_new"]
        binds \\ nub called `shouldBe` []

    it "checks that a JVM unit fits in its C type range" $ do
        files <- Jvm.generate emptyDocs <$> model
        [ Text.strip l | (f, t) <- files, "/FooWeight.kt" `isSuffixOf` f, l <- Text.lines t, "require" `Text.isInfixOf` l ]
            `shouldBe` ["require(value in 0..0xFFFF) { \"FooWeight must fit in uint16_t, got $value\" }"]

    it "reads a received unit as written by C on the JVM" $ do
        files <- Jvm.generate emptyDocs <$> model
        [ Text.strip l | (f, t) <- files, "EventReader.kt" `isSuffixOf` f, l <- Text.lines t, "FooWeight(" `Text.isInfixOf` l ]
            `shouldBe` ["FooEvent.BarWeight(FooBarNumber(buf.int), FooWeight(buf.int))"]
