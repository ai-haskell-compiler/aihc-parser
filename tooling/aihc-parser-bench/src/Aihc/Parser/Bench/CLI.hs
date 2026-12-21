{-# LANGUAGE LambdaCase #-}

-- | Command-line interface for @aihc-parser-bench@.
module Aihc.Parser.Bench.CLI
  ( Options (..),
    Command (..),
    GenerateOptions (..),
    BenchOptions (..),
    ReportOptions (..),
    AihcCompiled (..),
    MeasureOptions (..),
    CoverageOptions (..),
    AihcBaseOptions (..),
    ParserChoice (..),
    BenchTask (..),
    benchTaskName,
    OutputFormat (..),
    FilterOptions (..),
    optionsParser,
    optionsParserInfo,
    parseOptionsIO,
  )
where

import Options.Applicative

-- | Which parser to use for benchmarking or filtering.
data ParserChoice
  = ParserAihc
  | -- | The flatparse port of the aihc-parser grammar.
    ParserFlat
  | ParserHse
  | ParserGhc
  deriving (Eq, Show)

-- | The work that the bench command measures for each file.
data BenchTask
  = -- | Parse the full module.
    TaskModule
  | -- | Read the LANGUAGE pragmas at the top of the module. This step reads
    -- the raw source, before CPP, thus it must not fail on bad input.
    TaskExtensions
  | -- | Parse the module header and the imports. This step must not parse
    -- or lex all of the module.
    TaskImports
  deriving (Eq, Show)

-- | The name of a task on the command line and in the output.
benchTaskName :: BenchTask -> String
benchTaskName TaskModule = "module"
benchTaskName TaskExtensions = "extensions"
benchTaskName TaskImports = "imports"

-- | Output format for benchmark results.
data OutputFormat
  = FormatHuman
  | FormatJson
  | FormatCsv
  deriving (Eq, Show)

-- | Filter options for tarball generation.
data FilterOptions = FilterOptions
  { filterAihc :: !Bool,
    filterHse :: !Bool,
    filterGhc :: !Bool
  }
  deriving (Eq, Show)

-- | Options for the generate subcommand.
data GenerateOptions = GenerateOptions
  { genSnapshot :: !String,
    genOutput :: !(Maybe FilePath),
    genFilters :: !FilterOptions,
    genCacheDir :: !(Maybe FilePath),
    genOffline :: !Bool,
    genVerbose :: !Bool,
    genDryRun :: !Bool,
    genPreprocess :: !Bool
  }
  deriving (Eq, Show)

-- | Options for the bench subcommand.
data BenchOptions = BenchOptions
  { benchTarball :: !FilePath,
    benchParser :: !ParserChoice,
    benchLexerOnly :: !Bool,
    benchTask :: !BenchTask,
    benchWarmup :: !Int,
    benchIterations :: !Int,
    benchOutput :: !OutputFormat,
    benchGcStats :: !Bool,
    benchPreprocessOnce :: !Bool,
    benchNoCpp :: !Bool
  }
  deriving (Eq, Show)

-- | Options for the report subcommand.
data ReportOptions = ReportOptions
  { reportSnapshot :: !String,
    reportOutput :: !FilePath,
    reportOffline :: !Bool,
    -- | The @aihc-parser-bench-aihc@ executable that AIHC compiled. When it
    -- is given, the report has a row for aihc-parser compiled by AIHC.
    reportAihcCompiled :: !(Maybe AihcCompiled)
  }
  deriving (Eq, Show)

-- | An AIHC-compiled measurement executable, and the AIHC version that
-- compiled it.
data AihcCompiled = AihcCompiled
  { aihcCompiledExe :: !FilePath,
    aihcCompiledVersion :: !String
  }
  deriving (Eq, Show)

-- | Options for the internal parser measurement subprocess.
data MeasureOptions = MeasureOptions
  { measureSnapshot :: !String,
    measureOffline :: !Bool,
    measureParser :: !ParserChoice
  }
  deriving (Eq, Show)

-- | Options for the @aihc-base@ subcommand: a small fixed-corpus benchmark
-- that parses a pinned checkout of @core-libs/aihc-base@ and forces every
-- resulting module with @deepseq@.
data AihcBaseOptions = AihcBaseOptions
  { -- | Root of the @aihc-base@ source tree to scan for @.hs@ files.
    aihcBaseSource :: !FilePath,
    aihcBaseWarmup :: !Int,
    aihcBaseIterations :: !Int,
    aihcBaseOutput :: !OutputFormat,
    aihcBaseGcStats :: !Bool
  }
  deriving (Eq, Show)

-- | Options for the coverage subcommand.
data CoverageOptions = CoverageOptions
  { coverageSnapshot :: !String,
    coverageOffline :: !Bool,
    coverageVerbose :: !Bool,
    -- | When non-empty, only these packages are checked.
    coveragePackages :: ![String]
  }
  deriving (Eq, Show)

-- | Top-level command.
data Command
  = CmdGenerate !GenerateOptions
  | CmdBench !BenchOptions
  | CmdReport !ReportOptions
  | CmdMeasure !MeasureOptions
  | CmdCoverage !CoverageOptions
  | CmdAihcBase !AihcBaseOptions
  deriving (Show)

-- | Top-level options.
newtype Options = Options
  { optCommand :: Command
  }
  deriving (Show)

-- | Parse command-line options.
parseOptionsIO :: IO Options
parseOptionsIO = execParser optionsParserInfo

optionsParserInfo :: ParserInfo Options
optionsParserInfo =
  info
    (optionsParser <**> helper)
    ( fullDesc
        <> progDesc "Generate stackage tarballs and benchmark Haskell parsers"
        <> header "aihc-parser-bench - Haskell parser benchmarking tool"
    )

optionsParser :: Parser Options
optionsParser = Options <$> commandParser

commandParser :: Parser Command
commandParser =
  hsubparser
    ( command
        "generate"
        ( info
            (CmdGenerate <$> generateParser)
            (progDesc "Generate a tarball of Haskell sources from Stackage")
        )
        <> command
          "coverage"
          ( info
              (CmdCoverage <$> coverageOptionsParser)
              (progDesc "Report how many Stackage packages aihc-parser parses")
          )
        <> command
          "bench"
          ( info
              (CmdBench <$> benchOptionsParser)
              (progDesc "Benchmark parsing performance on a tarball")
          )
        <> command
          "aihc-base"
          ( info
              (CmdAihcBase <$> aihcBaseOptionsParser)
              (progDesc "Benchmark parsing a pinned checkout of aihc-base, forcing every module")
          )
        <> command
          "report"
          ( info
              (CmdReport <$> reportOptionsParser)
              (progDesc "Generate BENCHMARKS.md with relative Stackage benchmark ratios")
          )
        <> ( command
               "report-measure"
               ( info
                   (CmdMeasure <$> measureOptionsParser)
                   (progDesc "Measure one parser in an isolated subprocess")
               )
               <> internal
           )
    )

generateParser :: Parser GenerateOptions
generateParser =
  GenerateOptions
    <$> strOption
      ( long "snapshot"
          <> metavar "NAME"
          <> value "lts-24.36"
          <> showDefault
          <> help "Stackage snapshot name"
      )
    <*> optional
      ( strOption
          ( long "output"
              <> short 'o'
              <> metavar "FILE"
              <> help "Output tarball path (default: stackage-<snapshot>.tar.gz)"
          )
      )
    <*> filterOptionsParser
    <*> optional
      ( strOption
          ( long "cache-dir"
              <> metavar "DIR"
              <> help "Cache directory for downloads"
          )
      )
    <*> switch
      ( long "offline"
          <> help "Only use cached packages"
      )
    <*> switch
      ( long "verbose"
          <> short 'v'
          <> help "Print progress information"
      )
    <*> switch
      ( long "dry-run"
          <> help "List packages without downloading or creating tarball"
      )
    <*> switch
      ( long "preprocess"
          <> help "Preprocess sources with CPP before adding to tarball"
      )

filterOptionsParser :: Parser FilterOptions
filterOptionsParser =
  FilterOptions
    <$> switch
      ( long "filter-aihc"
          <> help "Only include packages parseable by aihc-parser"
      )
    <*> switch
      ( long "filter-hse"
          <> help "Only include packages parseable by haskell-src-exts"
      )
    <*> switch
      ( long "filter-ghc"
          <> help "Only include packages parseable by ghc-lib-parser"
      )

benchOptionsParser :: Parser BenchOptions
benchOptionsParser =
  BenchOptions
    <$> strArgument
      ( metavar "TARBALL"
          <> help "Tarball of Haskell sources to benchmark"
      )
    <*> option
      parseParserChoice
      ( long "parser"
          <> short 'p'
          <> metavar "PARSER"
          <> value ParserAihc
          <> showDefaultWith
            ( \case
                ParserAihc -> "aihc"
                ParserFlat -> "flat"
                ParserHse -> "hse"
                ParserGhc -> "ghc"
            )
          <> help "Parser to use: aihc, flat, hse, ghc"
      )
    <*> switch
      ( long "lexer-only"
          <> help "Lex but don't parse (aihc and flat only)"
      )
    <*> option
      parseBenchTask
      ( long "task"
          <> metavar "TASK"
          <> value TaskModule
          <> showDefaultWith benchTaskName
          <> help
            ( "Work to measure: module (parse all of the module), "
                ++ "extensions (read the LANGUAGE pragmas from the source before CPP), "
                ++ "imports (parse the module header and the imports only)"
            )
      )
    <*> option
      auto
      ( long "warmup"
          <> metavar "N"
          <> value 1
          <> showDefault
          <> help "Number of warmup iterations"
      )
    <*> option
      auto
      ( long "iterations"
          <> metavar "N"
          <> value 3
          <> showDefault
          <> help "Number of benchmark iterations"
      )
    <*> option
      parseOutputFormat
      ( long "output"
          <> short 'o'
          <> metavar "FORMAT"
          <> value FormatHuman
          <> help "Output format: human, json, csv (default: human)"
      )
    <*> switch
      ( long "gc-stats"
          <> help "Include GC statistics (requires +RTS -T)"
      )
    <*> switch
      ( long "preprocess-once"
          <> help "Preprocess the corpus once before timed benchmark iterations"
      )
    <*> switch
      ( long "no-cpp"
          <> help "Suppress CPP preprocessing even if CPP is enabled in sources"
      )

parseParserChoice :: ReadM ParserChoice
parseParserChoice = eitherReader $ \s ->
  case s of
    "aihc" -> Right ParserAihc
    "flat" -> Right ParserFlat
    "hse" -> Right ParserHse
    "ghc" -> Right ParserGhc
    _ -> Left $ "Unknown parser: " ++ s ++ ". Expected: aihc, flat, hse, or ghc"

parseBenchTask :: ReadM BenchTask
parseBenchTask = eitherReader $ \s ->
  case s of
    "module" -> Right TaskModule
    "extensions" -> Right TaskExtensions
    "imports" -> Right TaskImports
    _ -> Left $ "Unknown task: " ++ s ++ ". Expected: module, extensions, or imports"

parseOutputFormat :: ReadM OutputFormat
parseOutputFormat = eitherReader $ \s ->
  case s of
    "human" -> Right FormatHuman
    "json" -> Right FormatJson
    "csv" -> Right FormatCsv
    _ -> Left $ "Unknown format: " ++ s ++ ". Expected: human, json, or csv"

reportOptionsParser :: Parser ReportOptions
reportOptionsParser =
  ReportOptions
    <$> strOption
      ( long "snapshot"
          <> metavar "NAME"
          <> value "lts-24.36"
          <> showDefault
          <> help "Stackage snapshot name"
      )
    <*> strOption
      ( long "output"
          <> short 'o'
          <> metavar "FILE"
          <> value "BENCHMARKS.md"
          <> showDefault
          <> help "Markdown output path"
      )
    <*> switch
      ( long "offline"
          <> help "Only use cached packages"
      )
    <*> optional
      ( AihcCompiled
          <$> strOption
            ( long "aihc-compiled-exe"
                <> metavar "FILE"
                <> help "The aihc-parser-bench-aihc executable that AIHC compiled. Adds a row for aihc-parser compiled by AIHC"
            )
          <*> strOption
            ( long "aihc-version"
                <> metavar "VERSION"
                <> help "The AIHC version that compiled --aihc-compiled-exe"
            )
      )

measureOptionsParser :: Parser MeasureOptions
measureOptionsParser =
  MeasureOptions
    <$> strOption
      ( long "snapshot"
          <> metavar "NAME"
      )
    <*> switch
      ( long "offline"
          <> help "Only use cached packages"
      )
    <*> option
      parseParserChoice
      ( long "parser"
          <> metavar "PARSER"
      )

coverageOptionsParser :: Parser CoverageOptions
coverageOptionsParser =
  CoverageOptions
    <$> strOption
      ( long "snapshot"
          <> metavar "NAME"
          <> value "lts-24.36"
          <> showDefault
          <> help "Stackage snapshot name"
      )
    <*> switch
      ( long "offline"
          <> help "Only use cached packages"
      )
    <*> switch
      ( long "verbose"
          <> short 'v'
          <> help "Print every package that fails to parse, with its error"
      )
    <*> many
      ( strOption
          ( long "package"
              <> metavar "NAME"
              <> help "Only check this package (repeatable)"
          )
      )

aihcBaseOptionsParser :: Parser AihcBaseOptions
aihcBaseOptionsParser =
  AihcBaseOptions
    <$> strOption
      ( long "source"
          <> metavar "DIR"
          <> help "Root of the aihc-base source tree (nix run .#bench-aihc-base supplies the pinned checkout)"
      )
    <*> option
      auto
      ( long "warmup"
          <> metavar "N"
          <> value 1
          <> showDefault
          <> help "Number of warmup iterations"
      )
    <*> option
      auto
      ( long "iterations"
          <> metavar "N"
          <> value 5
          <> showDefault
          <> help "Number of benchmark iterations"
      )
    <*> option
      parseOutputFormat
      ( long "output"
          <> short 'o'
          <> metavar "FORMAT"
          <> value FormatHuman
          <> help "Output format: human, json, csv (default: human)"
      )
    <*> switch
      ( long "gc-stats"
          <> help "Include GC statistics (requires +RTS -T)"
      )
