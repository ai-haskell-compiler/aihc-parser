{-# LANGUAGE OverloadedStrings #-}

-- | A file format for a preprocessed benchmark corpus.
--
-- The GHC-compiled benchmark writes the corpus. The AIHC-compiled benchmark
-- reads it. The format uses only 'BS.ByteString' operations, thus AIHC can
-- compile the reader.
--
-- The file starts with the line @aihc-bench-corpus 1@. Then each entry has
-- these fields: the file path, the language name, the number of extension
-- names, each extension name, and the UTF-8 source. Each field is a decimal
-- byte count, a colon, and the bytes. An empty language field means that the
-- entry has no language name. Otherwise, the field is @=@ and the name.
module Aihc.Parser.Bench.CorpusFile
  ( CorpusEntry (..),
    encodeCorpus,
    decodeCorpus,
  )
where

import Control.DeepSeq (NFData (..))
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

-- | One Haskell file of the corpus, after CPP.
data CorpusEntry = CorpusEntry
  { corpusEntryPath :: !FilePath,
    corpusEntryLanguage :: !(Maybe String),
    corpusEntryExtensions :: ![String],
    corpusEntrySource :: !Text
  }
  deriving (Eq, Show)

instance NFData CorpusEntry where
  rnf (CorpusEntry path language extensions source) =
    rnf path `seq` rnf language `seq` rnf extensions `seq` rnf source

magic :: BS.ByteString
magic = "aihc-bench-corpus 1\n"

-- | Encode a corpus.
encodeCorpus :: [CorpusEntry] -> LBS.ByteString
encodeCorpus entries =
  B.toLazyByteString (B.byteString magic <> foldMap entry entries)
  where
    entry (CorpusEntry path language extensions source) =
      field (stringBytes path)
        <> field (maybe BS.empty (("=" <>) . stringBytes) language)
        <> field (BS8.pack (show (length extensions)))
        <> foldMap (field . stringBytes) extensions
        <> field (TE.encodeUtf8 source)
    field bytes =
      B.intDec (BS.length bytes) <> B.char7 ':' <> B.byteString bytes
    stringBytes = TE.encodeUtf8 . T.pack

-- | Decode a corpus.
decodeCorpus :: BS.ByteString -> Either String [CorpusEntry]
decodeCorpus input =
  case BS.stripPrefix magic input of
    Nothing -> Left "the file is not a benchmark corpus"
    Just rest -> entries rest
  where
    entries bytes
      | BS.null bytes = Right []
      | otherwise = do
          (path, afterPath) <- field bytes
          (language, afterLanguage) <- field afterPath
          (countBytes, afterCount) <- field afterLanguage
          count <- case BS8.readInt countBytes of
            Just (n, remaining) | BS.null remaining, n >= 0 -> Right n
            _ -> Left "bad extension count"
          (extensions, afterExtensions) <- fields count afterCount
          (source, afterSource) <- field afterExtensions
          let entry =
                CorpusEntry
                  { corpusEntryPath = bytesString path,
                    corpusEntryLanguage = bytesString <$> BS.stripPrefix "=" language,
                    corpusEntryExtensions = map bytesString extensions,
                    corpusEntrySource = TE.decodeUtf8 source
                  }
          (entry :) <$> entries afterSource
    fields :: Int -> BS.ByteString -> Either String ([BS.ByteString], BS.ByteString)
    fields 0 bytes = Right ([], bytes)
    fields n bytes = do
      (first, afterFirst) <- field bytes
      (others, remaining) <- fields (n - 1) afterFirst
      Right (first : others, remaining)
    field bytes =
      case BS8.readInt bytes of
        Just (size, afterSize)
          | size >= 0,
            Just body <- BS.stripPrefix ":" afterSize,
            BS.length body >= size ->
              Right (BS.splitAt size body)
        _ -> Left "bad field"
    bytesString = T.unpack . TE.decodeUtf8
