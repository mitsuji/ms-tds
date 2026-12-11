-- | The code page of a collation, and the decoding of non-Unicode strings
-- (@char@, @varchar@, @text@) with it.
--
-- The code page comes from the SQL sort order of a SQL collation
-- (@SQL_Latin1_General_CP1_CI_AS@, ...), from the UTF-8 flag (the @_UTF8@
-- collations of SQL Server 2019), or from the locale (LCID) of a Windows
-- collation (@Japanese_CI_AS@, ...), as documented by Microsoft for the
-- collations and the ANSI code pages of the locales.
module Database.Tds.Primitives.CodePage
  ( collationCodePage
  , decodeCodePage
  , encodeCodePage
  ) where

import Data.Bits ((.&.), shiftR)
import Data.Word (byteSwap32)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.IORef
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word32, Word8)
import qualified GHC.Foreign as GF
import GHC.IO.Encoding (TextEncoding, mkTextEncoding)
import System.IO.Unsafe (unsafePerformIO)
import Control.Exception (SomeException, try, evaluate)

import Database.Tds.Primitives.Collation (Collation (..))


-- | The code page of a collation (65001: UTF-8).
collationCodePage :: Collation -> Int
collationCodePage (Collation coll sortId)
  | sortId /= 0, Just cp <- sortOrderCodePage sortId = cp
  | utf8 = 65001
  | otherwise = localeCodePage lcid
  where
    -- the four bytes are little endian on the wire (ms-tds reads them big endian)
    le = byteSwap32 coll :: Word32
    lcid = fromIntegral (le .&. 0xffff) :: Int
    utf8 = (le `shiftR` 26) .&. 1 == 1

-- | SQL collations: the code page of their sort order.
sortOrderCodePage :: Word8 -> Maybe Int
sortOrderCodePage s
  | s `elem` [30 .. 34] = Just 437
  | s `elem` [40 .. 44] ++ [49] ++ [55 .. 61] = Just 850
  | s `elem` [51 .. 54] ++ [183 .. 186] = Just 1252
  | s `elem` [80 .. 96] = Just 1250
  | s `elem` [104 .. 108] = Just 1251
  | s `elem` [112 .. 114] ++ [120 .. 122] ++ [124] = Just 1253
  | s `elem` [128 .. 130] = Just 1254
  | s `elem` [136 .. 138] = Just 1255
  | s `elem` [144 .. 146] = Just 1256
  | s `elem` [152 .. 160] = Just 1257
  | otherwise = Nothing

-- | Windows collations: the ANSI code page of the locale.
localeCodePage :: Int -> Int
localeCodePage lcid = case M.lookup lcid exceptions of
  Just cp -> cp
  Nothing -> M.findWithDefault 1252 (lcid .&. 0x3ff) byLanguage
  where
    -- languages written in more than one script
    exceptions = M.fromList
      [ (0x041a, 1250), (0x081a, 1250), (0x141a, 1250)  -- Croatian, Serbian / Bosnian (Latin)
      , (0x0c1a, 1251), (0x201a, 1251)                  -- Serbian / Bosnian (Cyrillic)
      , (0x042c, 1254), (0x082c, 1251)                  -- Azeri (Latin / Cyrillic)
      , (0x0443, 1254), (0x0843, 1251)                  -- Uzbek (Latin / Cyrillic)
      , (0x0404, 950), (0x0c04, 950), (0x1404, 950)     -- Chinese (traditional)
      , (0x0804, 936), (0x1004, 936)                    -- Chinese (simplified)
      ]
    -- primary language (the low 10 bits of the LCID)
    byLanguage = M.fromList $
      [ (l, 1250) | l <- [0x05, 0x0e, 0x15, 0x18, 0x1b, 0x1c, 0x24, 0x42] ] ++  -- Czech, Hungarian, Polish, Romanian, Slovak, Albanian, Slovenian, Turkmen
      [ (l, 1251) | l <- [0x02, 0x19, 0x22, 0x23, 0x2f, 0x3f, 0x40, 0x44, 0x50, 0x6d, 0x85] ] ++  -- Bulgarian, Russian, Ukrainian, Belarusian, Macedonian, Kazakh, Kyrgyz, Tatar, Mongolian, Bashkir, Yakut
      [ (0x08, 1253)                     -- Greek
      , (0x1f, 1254)                     -- Turkish
      , (0x0d, 1255)                     -- Hebrew
      ] ++
      [ (l, 1256) | l <- [0x01, 0x20, 0x29, 0x80, 0x8c] ] ++  -- Arabic, Urdu, Farsi, Uyghur, Dari
      [ (l, 1257) | l <- [0x25, 0x26, 0x27] ] ++  -- Estonian, Latvian, Lithuanian
      [ (0x2a, 1258)                     -- Vietnamese
      , (0x1e, 874)                      -- Thai
      , (0x11, 932)                      -- Japanese
      , (0x12, 949)                      -- Korean
      , (0x04, 936)                      -- Chinese
      ]


-- | Decode bytes in a code page; invalid bytes become U+FFFD. 'Nothing'
-- when the code page is not available on this system (GHC uses iconv on
-- POSIX systems and the code pages of Windows).
decodeCodePage :: Int -> B.ByteString -> Maybe T.Text
decodeCodePage 65001 bs = Just (TE.decodeUtf8With lenientDecode bs)
decodeCodePage cp bs
  | B.all (< 0x80) bs = Just (TE.decodeLatin1 bs)  -- ASCII: the same in these code pages
  | otherwise = case encoding cp of
      -- a NUL at the end: iconv holds back the last character of CP1255 /
      -- CP1258 (it may combine with a following mark) until something follows
      Just enc -> Just $ unsafePerformIO $ BU.unsafeUseAsCStringLen (B.snoc bs 0) $ \cs ->
        T.pack . dropNul <$> GF.peekCStringLen enc cs
      Nothing | cp == 1258 -> Just (decode1258 bs)
              | otherwise -> Nothing
{-# NOINLINE decodeCodePage #-}

-- | CP1258 (Vietnamese), which GHC cannot make with iconv: a single-byte
-- code page. The combining marks (tones) are not composed with the letter
-- before them.
decode1258 :: B.ByteString -> T.Text
decode1258 = T.pack . map ch . B.unpack
  where
    ch b | b < 0x80 = toEnum (fromIntegral b)
         | otherwise = toEnum (IM.findWithDefault 0xfffd (fromIntegral b) high)
    high = IM.fromList (zip [0x80 ..] cp1258High)

-- | The characters of the bytes 0x80 - 0xff of CP1258 (U+FFFD: undefined).
cp1258High :: [Int]
cp1258High =
  [ 0x20ac, 0xfffd, 0x201a, 0x0192, 0x201e, 0x2026, 0x2020, 0x2021
  , 0x02c6, 0x2030, 0xfffd, 0x2039, 0x0152, 0xfffd, 0xfffd, 0xfffd
  , 0xfffd, 0x2018, 0x2019, 0x201c, 0x201d, 0x2022, 0x2013, 0x2014
  , 0x02dc, 0x2122, 0xfffd, 0x203a, 0x0153, 0xfffd, 0xfffd, 0x0178
  , 0x00a0, 0x00a1, 0x00a2, 0x00a3, 0x00a4, 0x00a5, 0x00a6, 0x00a7
  , 0x00a8, 0x00a9, 0x00aa, 0x00ab, 0x00ac, 0x00ad, 0x00ae, 0x00af
  , 0x00b0, 0x00b1, 0x00b2, 0x00b3, 0x00b4, 0x00b5, 0x00b6, 0x00b7
  , 0x00b8, 0x00b9, 0x00ba, 0x00bb, 0x00bc, 0x00bd, 0x00be, 0x00bf
  , 0x00c0, 0x00c1, 0x00c2, 0x0102, 0x00c4, 0x00c5, 0x00c6, 0x00c7
  , 0x00c8, 0x00c9, 0x00ca, 0x00cb, 0x0300, 0x00cd, 0x00ce, 0x00cf
  , 0x0110, 0x00d1, 0x0309, 0x00d3, 0x00d4, 0x01a0, 0x00d6, 0x00d7
  , 0x00d8, 0x00d9, 0x00da, 0x00db, 0x00dc, 0x01af, 0x0303, 0x00df
  , 0x00e0, 0x00e1, 0x00e2, 0x0103, 0x00e4, 0x00e5, 0x00e6, 0x00e7
  , 0x00e8, 0x00e9, 0x00ea, 0x00eb, 0x0301, 0x00ed, 0x00ee, 0x00ef
  , 0x0111, 0x00f1, 0x0323, 0x00f3, 0x00f4, 0x01a1, 0x00f6, 0x00f7
  , 0x00f8, 0x00f9, 0x00fa, 0x00fb, 0x00fc, 0x01b0, 0x20ab, 0x00ff
  ]

-- | Encode text in a code page (for @char@ / @varchar@ / @text@ values of a
-- collation). 'Nothing' when the code page is not available on this system
-- or a character has no byte sequence in it.
encodeCodePage :: Int -> T.Text -> Maybe B.ByteString
encodeCodePage 65001 t = Just (TE.encodeUtf8 t)
encodeCodePage cp t
  | T.all (< '\x80') t = Just (TE.encodeUtf8 t)  -- ASCII: the same in these code pages
  | otherwise = case encodingWith "" cp of
      Just enc -> unsafePerformIO $ do
        r <- try $ GF.withCStringLen enc (T.unpack t) B.packCStringLen >>= evaluate
        return $ either (\ex -> const Nothing (ex :: SomeException)) Just r
      Nothing | cp == 1258 -> B.pack <$> mapM enc1258 (T.unpack t)
              | otherwise -> Nothing
  where
    enc1258 c | c < '\x80' = Just (toEnum (fromEnum c))
              | otherwise = M.lookup c high1258
{-# NOINLINE encodeCodePage #-}

high1258 :: M.Map Char Word8
high1258 = M.fromList [ (toEnum (fromIntegral u), b) | (b, u) <- zip [0x80 ..] cp1258High, u /= 0xfffd ]

dropNul :: String -> String
dropNul s = case reverse s of
  '\0' : r -> reverse r
  _ -> s

-- | The encodings made so far, by suffix and code page (Nothing: not
-- available on this system).
encodings :: IORef (M.Map (String, Int) (Maybe TextEncoding))
encodings = unsafePerformIO (newIORef M.empty)
{-# NOINLINE encodings #-}

-- | For decoding: invalid bytes do not fail.
encoding :: Int -> Maybe TextEncoding
encoding = encodingWith "//TRANSLIT"

encodingWith :: String -> Int -> Maybe TextEncoding
encodingWith suffix cp = unsafePerformIO $ do
  m <- readIORef encodings
  case M.lookup (suffix, cp) m of
    Just e -> return e
    Nothing -> do
      r <- try (mkTextEncoding ("CP" ++ show cp ++ suffix) >>= evaluate)
      let e = either (\ex -> const Nothing (ex :: SomeException)) Just r
      atomicModifyIORef' encodings (\m' -> (M.insert (suffix, cp) e m', ()))
      return e
{-# NOINLINE encodingWith #-}
