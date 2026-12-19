{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Apigen.Check               as Check
import qualified Apigen.Knowledge           as Knowledge
import qualified Apigen.Language.C          as C
import qualified Apigen.Language.Cpp        as Cpp
import qualified Apigen.Language.Dart       as Dart
import qualified Apigen.Language.Go         as Go
import qualified Apigen.Language.Haskell    as Haskell
import qualified Apigen.Language.Js         as Js
import qualified Apigen.Language.Jvm        as Jvm
import qualified Apigen.Language.Python     as Python
import qualified Apigen.Language.Rust       as Rust
import           Apigen.Model               (docsAfterTypes)
import qualified Apigen.Parser              as Parser
import           Apigen.Parser.AST          (Model)
import qualified Apigen.Parser.AST          as T
import           Apigen.Parser.Compat       (useCompatForms)
import           Apigen.Parser.Docs         (Docs)
import qualified Apigen.Parser.Docs         as Docs
import qualified Apigen.Parser.Semantic     as Semantic
import           Apigen.Parser.SymbolTable  (Name)
import           Apigen.Semantic            (SemanticModel)
import qualified Apigen.Semantic            as S
import           Control.Monad              (when)
import qualified Data.Aeson.Encode.Pretty   as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS
import           Data.List                  ((\\))
import qualified Data.Map.Strict
import qualified Data.Text                  as Text
import qualified Data.Text.IO               as Text
import           Language.Cimple            (Lexeme (..))
import           Language.Cimple.IO         (parseProgram, parseText)
import qualified Language.Cimple.Program    as Program
import           Options.Applicative
import           System.Directory           (createDirectoryIfMissing)
import           System.Exit                (exitFailure)
import           System.FilePath            (takeDirectory, (</>))
import           System.IO                  (hPutStrLn, stderr)


data Options = Options
    { optNoRoundtrip :: Bool
    , optStrict      :: Bool
    , optVerbose     :: Bool
    , optOutputs     :: [OutputFormat]
    , optContext     :: [FilePath]
    , optInputs      :: [FilePath]
    }

data OutputFormat
    = FormatCheck
    | FormatJSON FilePath
    | FormatFacts FilePath
    | FormatC FilePath
    | FormatCpp FilePath
    | FormatHaskell (Maybe FilePath)
    | FormatRust Rust.Options (Maybe FilePath)
    | FormatPython (Maybe FilePath)
    | FormatJvm (Maybe FilePath)
    | FormatDart (Maybe FilePath)
    | FormatGo (Maybe FilePath)
    | FormatJs (Maybe FilePath)

options :: Parser Options
options = Options
    <$> switch (long "no-roundtrip" <> help "Disable round-trip check")
    <*> switch (long "strict" <> help "Enable strict mode with non-standard mapping diagnostics")
    <*> switch (long "verbose" <> help "Enable verbose output")
    <*> many (
            flag' FormatCheck (long "check" <> help "Check that the headers follow the conventions the bindings rely on")
        <|> (FormatJSON <$> strOption (long "json" <> metavar "FILE" <> help "Output JSON to FILE"))
        <|> (FormatFacts <$> strOption (long "facts" <> metavar "FILE" <> help "Output facts not yet expressed in the headers to FILE"))
        <|> (FormatC    <$> strOption (long "c"    <> metavar "FILE" <> help "Output C to FILE"))
        <|> (FormatCpp  <$> strOption (long "cpp-out" <> metavar "DIR" <> help "Output C++ (cpp-toxcore-c) bindings to DIR"))
        <|> (FormatHaskell
                <$> (   Just <$> strOption (long "hs-out" <> metavar "DIR" <> help "Output Haskell (hs-toxcore-c) bindings to DIR")
                    <|> flag' Nothing (long "hs" <> help "Output Haskell bindings to stdout")
                    )
            )
        <|> (FormatRust
                <$> rustOptions
                <*> (   Just <$> strOption (long "rs-out" <> metavar "DIR" <> help "Output Rust to DIR")
                    <|> flag' Nothing (long "rs" <> help "Output Rust to stdout")
                    )
            )
        <|> (FormatPython
                <$> (   Just <$> strOption (long "py-out" <> metavar "DIR" <> help "Output Python (Cython) to DIR")
                    <|> flag' Nothing (long "py" <> help "Output Python (Cython) to stdout")
                    )
            )
        <|> (FormatJvm
                <$> (   Just <$> strOption (long "jvm-out" <> metavar "DIR" <> help "Output JVM (jvm-toxcore-c) bindings to DIR")
                    <|> flag' Nothing (long "jvm" <> help "Output JVM bindings to stdout")
                    )
            )
        <|> (FormatDart
                <$> (   Just <$> strOption (long "dart-out" <> metavar "DIR" <> help "Output Dart bindings to DIR")
                    <|> flag' Nothing (long "dart" <> help "Output Dart bindings to stdout")
                    )
            )
        <|> (FormatGo
                <$> (   Just <$> strOption (long "go-out" <> metavar "DIR" <> help "Output Go bindings to DIR")
                    <|> flag' Nothing (long "go" <> help "Output Go bindings to stdout")
                    )
            )
        <|> (FormatJs
                <$> (   Just <$> strOption (long "js-out" <> metavar "DIR" <> help "Output JavaScript (js-toxcore-c) bindings to DIR")
                    <|> flag' Nothing (long "js" <> help "Output JavaScript bindings to stdout")
                    )
            )
        )
    <*> many (strOption (long "context" <> metavar "FILE" <> help "Header to look up names in without generating bindings"))
    <*> some (strArgument (metavar "FILE..." <> help "Input files"))

rustOptions :: Parser Rust.Options
rustOptions = Rust.Options
    <$> switch (long "types-only" <> help "Generate only types")


generate :: Options -> (Model (Lexeme Name) -> S.SemanticModel) -> Docs -> Model (Lexeme Name) -> OutputFormat -> IO ()
generate _ toSem _ model FormatCheck = do
    let diagnostics = Check.check (toSem model) model
    printDiagnostics diagnostics
    when (null diagnostics) $ hPutStrLn stderr "No problems found."
generate opts toSem _docs model (FormatJSON output) = do
    let sem1 = toSem model
    printDiagnostics (S.diagnostics sem1)
    if optNoRoundtrip opts
        then LBS.writeFile output (Aeson.encodePretty sem1)
        else do
            -- Emit one C file per header, because 'bestResourceForDecl' checks
            -- which header declares a resource.
            let loweredModules = C.generateModules sem1
                parseUnit (fp, txt) = fmap ((,) fp) (parseText txt)
            case mapM parseUnit loweredModules of
                Left err -> do
                    Text.putStrLn $ "Round-trip failed to parse generated C: " <> Text.pack err
                    let expected = output <> ".expected"
                    LBS.writeFile expected (Aeson.encodePretty sem1)
                    Text.putStrLn $ "Expected model saved to: " <> Text.pack expected
                    exitFailure
                Right units2 -> do
                    let model2 = Parser.parseModel units2
                        sem2 = toSem model2
                    -- Ignore diagnostics; warnings are about things the
                    -- generated C omits.
                    if sem1 { S.diagnostics = [] } == sem2 { S.diagnostics = [] }
                        then LBS.writeFile output (Aeson.encodePretty sem1)
                        else do
                            Text.putStrLn "Semantic round-trip check failed!"
                            diffModels sem1 sem2
                            let expected = output <> ".expected"
                                actual = output <> ".actual"
                            LBS.writeFile expected (Aeson.encodePretty sem1)
                            LBS.writeFile actual (Aeson.encodePretty sem2)
                            Text.putStrLn $ "Expected model saved to: " <> Text.pack expected
                            Text.putStrLn $ "Actual model saved to:   " <> Text.pack actual
                            exitFailure
generate _ toSem _docs model (FormatFacts output) =
    Text.writeFile output $ Knowledge.factReport (toSem model)
generate _ toSem _docs model (FormatC output) = do
    let sem = toSem model
    printDiagnostics (S.diagnostics sem)
    Text.writeFile output $ C.generate sem
generate opts toSem docs model (FormatCpp dir) = do
    let sem = toSem model
    printDiagnostics (S.diagnostics sem)
    mapM_ (\(file, text) -> do
        let path = dir </> file
        createDirectoryIfMissing True (takeDirectory path)
        Text.writeFile path text
        when (optVerbose opts) $ putStrLn $ "Generated " <> path) (Cpp.generate (docsAfterTypes sem docs) sem)
generate opts toSem docs model (FormatHaskell outputDir) = do
    let sem = toSem model
    printDiagnostics (S.diagnostics sem)
    let generated = Haskell.generate (docsAfterTypes sem docs) sem
    case outputDir of
        Just dir -> do
            mapM_ (\(file, text) -> do
                let path = dir </> file
                createDirectoryIfMissing True (takeDirectory path)
                Text.writeFile path text
                when (optVerbose opts) $ putStrLn $ "Generated " <> path) generated
        Nothing ->
            mapM_ (\(file, text) -> do
                Text.putStrLn $ "-- " <> Text.pack file
                Text.putStrLn text) generated
generate opts toSem _docs model (FormatRust rsOpts outputDir) = do
    let sem = toSem model
    printDiagnostics (S.diagnostics sem)
    let generated = Rust.generate rsOpts sem
    case outputDir of
        Just dir -> do
            mapM_ (\(file, text) -> do
                let path = dir </> file
                createDirectoryIfMissing True (takeDirectory path)
                Text.writeFile path text
                when (optVerbose opts) $ putStrLn $ "Generated " <> path) generated
        Nothing ->
            mapM_ (\(file, text) -> do
                Text.putStrLn $ "-- " <> Text.pack file
                Text.putStrLn text) generated
generate opts toSem _docs model (FormatPython outputDir) = do
    let sem = toSem model
    printDiagnostics (S.diagnostics sem)
    let generated = Python.generate sem
    case outputDir of
        Just dir -> do
            mapM_ (\(file, text) -> do
                let path = dir </> file
                createDirectoryIfMissing True (takeDirectory path)
                Text.writeFile path text
                when (optVerbose opts) $ putStrLn $ "Generated " <> path) generated
        Nothing ->
            mapM_ (\(file, text) -> do
                Text.putStrLn $ "# " <> Text.pack file
                Text.putStrLn text) generated
generate opts toSem _docs model (FormatDart outputDir) = do
    let sem = toSem model
    printDiagnostics (S.diagnostics sem)
    let generated = Dart.generate sem
    case outputDir of
        Just dir -> do
            mapM_ (\(file, text) -> do
                let path = dir </> file
                createDirectoryIfMissing True (takeDirectory path)
                Text.writeFile path text
                when (optVerbose opts) $ putStrLn $ "Generated " <> path) generated
        Nothing ->
            mapM_ (\(file, text) -> do
                Text.putStrLn $ "// " <> Text.pack file
                Text.putStrLn text) generated
generate opts toSem docs model (FormatGo outputDir) = do
    let sem = toSem model
    printDiagnostics (S.diagnostics sem)
    let generated = Go.generate docs sem
    case outputDir of
        Just dir -> do
            mapM_ (\(file, text) -> do
                let path = dir </> file
                createDirectoryIfMissing True (takeDirectory path)
                Text.writeFile path text
                when (optVerbose opts) $ putStrLn $ "Generated " <> path) generated
        Nothing ->
            mapM_ (\(file, text) -> do
                Text.putStrLn $ "// " <> Text.pack file
                Text.putStrLn text) generated
generate opts toSem docs model (FormatJs outputDir) = do
    let sem = toSem model
    printDiagnostics (S.diagnostics sem)
    let generated = Js.generate docs sem
    case outputDir of
        Just dir -> do
            mapM_ (\(file, text) -> do
                let path = dir </> file
                createDirectoryIfMissing True (takeDirectory path)
                Text.writeFile path text
                when (optVerbose opts) $ putStrLn $ "Generated " <> path) generated
        Nothing ->
            mapM_ (\(file, text) -> do
                Text.putStrLn $ "// " <> Text.pack file
                Text.putStrLn text) generated
generate opts toSem docs model (FormatJvm outputDir) = do
    let sem = toSem model
    printDiagnostics (S.diagnostics sem)
    let generated = Jvm.generate (docsAfterTypes sem docs) sem
    case outputDir of
        Just dir -> do
            mapM_ (\(file, text) -> do
                let path = dir </> file
                createDirectoryIfMissing True (takeDirectory path)
                Text.writeFile path text
                when (optVerbose opts) $ putStrLn $ "Generated " <> path) generated
        Nothing ->
            mapM_ (\(file, text) -> do
                Text.putStrLn $ "// " <> Text.pack file
                Text.putStrLn text) generated


diffModels :: S.SemanticModel -> S.SemanticModel -> IO ()
diffModels m1 m2 = do
    diffList "Enums" S.enums S.enumName m1 m2
    diffList "Constants" S.constants S.constantName m1 m2
    diffList "Resources" S.resources S.resourceName m1 m2

diffList :: Eq a => Text.Text -> (S.SemanticModel -> [a]) -> (a -> Text.Text) -> S.SemanticModel -> S.SemanticModel -> IO ()
diffList label getList getName m1 m2 = do
    let l1 = getList m1
        l2 = getList m2
    if l1 /= l2
        then do
            let n1 = map getName l1
                n2 = map getName l2
                missing = n1 \\ n2
                extra = n2 \\ n1
                common = filter (`elem` n2) n1
                changed = filter (
                    \n ->
                        let v1 = case filter ((== n) . getName) l1 of (x:_) -> x; [] -> error "impossible v1"
                            v2 = case filter ((== n) . getName) l2 of (x:_) -> x; [] -> error "impossible v2"
                        in v1 /= v2) common
            if not (null missing && null extra && null changed)
                then do
                    Text.putStrLn $ label <> " differ:"
                    let report items pref = do
                            let (shown, others) = splitAt 10 items
                            mapM_ (Text.putStrLn . (("  " <> pref <> ": ") <>) ) shown
                            if not (null others)
                                then Text.putStrLn $ "  ... and " <> Text.pack (show (length others)) <> " more"
                                else return ()
                    report missing "Missing"
                    report extra "Extra"
                    report changed "Changed"
                else return ()
        else return ()


printDiagnostics :: [S.SDiagnostic] -> IO ()
printDiagnostics diagnostics = do
    mapM_ (hPutStrLn stderr . Text.unpack . formatDiagnostic) diagnostics
    when (any ((== S.Error) . S.severity) diagnostics) exitFailure
  where
    formatDiagnostic d =
        let loc = maybe "" (\l -> S.locFile l <> ":" <> Text.pack (show (S.locLine l)) <> ":" <> Text.pack (show (S.locColumn l)) <> ": ") (S.location d)
            sev = Text.pack (show (S.severity d)) <> ": "
        in loc <> sev <> S.message d


main :: IO ()
main = do
    opts <- execParser (info (options <**> helper) fullDesc)
    asts <- Program.toList <$> (parseProgram (optInputs opts) >>= getRight)
    when (optVerbose opts) $ hPutStrLn stderr $ "Parsed " ++ show (length asts) ++ " ASTs"
    let model = Parser.parseModel asts
        -- Kept outside SemanticModel because the C round-trip doesn't keep
        -- comments.
        docs  = Docs.extractDocs asts
    when (optVerbose opts) $ do
        hPutStrLn stderr $ "kdoc: extracted " ++ show (Data.Map.Strict.size (Docs.funcDocs docs)) ++ " function comments"
        hPutStrLn stderr $ "kdoc: extracted " ++ show (Data.Map.Strict.size (Docs.enumMemberDocs docs)) ++ " enum-member comments"
        hPutStrLn stderr $ "Model has " ++ show (length (T.modelMods model)) ++ " modules"
    let outputs = optOutputs opts
        hasRustFile = any (\o -> case o of FormatRust _ (Just _) -> True; _ -> False) outputs
        outputs' = filter (\o -> case o of FormatRust _ Nothing -> not hasRustFile; _ -> True) outputs
    -- Include input headers when parsing context headers so cross-references
    -- resolve.
    contextAsts <- if null (optContext opts) then return Nothing else
        Just . Program.toList <$> (parseProgram (optInputs opts ++ optContext opts) >>= getRight)
    let -- The check reads the API as declared in the headers. Bindings call the
        -- old forms instead, because the plain symbols are still the old ones.
        forOutput FormatCheck = id
        forOutput _           = useCompatForms
        toSem o m = Semantic.toSemanticWithContext (optStrict opts) m (Parser.parseModel . forOutput o <$> contextAsts)
    mapM_ (\o -> generate opts (toSem o) docs (Parser.parseModel (forOutput o asts)) o) outputs'
    where
        getRight (Left err) = fail err
        getRight (Right ok) = return ok
