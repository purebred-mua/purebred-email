-- This file is part of purebred-email
-- Copyright (C) 2018-2021  Fraser Tweedale
--
-- purebred-email is free software: you can redistribute it and/or modify
-- it under the terms of the GNU Affero General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- This program is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU Affero General Public License for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with this program.  If not, see <http://www.gnu.org/licenses/>.

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

{- |

@encoded-word@s for representing non-7bit ASCII data in headers
(RFC 2047 and RFC 2231).

-}
module Data.MIME.EncodedWord
  (
    decodeEncodedWord
  , decodeEncodedWords
  , EncodedWord
  , encodedWord
  , buildEncodedWord
  , encodeEncodedWords
  , chooseEncodedWordEncoding
  ) where

import Control.Applicative ((<|>), optional)
import Data.Either (partitionEithers)
import Data.List (groupBy)
import Data.Maybe (fromMaybe, isJust)
import Data.Monoid (Sum(Sum), Any(Any))

import Control.Lens (to, clonePrism, review, view, foldMapOf)
import Data.Attoparsec.ByteString
import Data.Attoparsec.ByteString.Char8 (char8)
import Data.ByteString.Lens (bytes)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import qualified Data.ByteString.Builder as Builder
import qualified Data.CaseInsensitive as CI
import Data.List.NonEmpty (NonEmpty((:|)), groupWith)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T

import Data.MIME.Charset
import Data.MIME.Error (EncodingError)
import Data.MIME.TransferEncoding
import Data.MIME.Base64
import Data.MIME.QuotedPrintable
import Data.IMF.Syntax (ci, takeTillString, isWsp)

{-# ANN module ("HLint: ignore Eta reduce" :: String) #-}

data EncodedWord = EncodedWord
  { _encodedWordCharset :: CI.CI B.ByteString
  , _encodedWordLanguage :: Maybe (CI.CI B.ByteString)
  , _encodedWordEncoding :: CI.CI B.ByteString
  , _encodedWordText :: B.ByteString
  }

instance HasTransferEncoding EncodedWord where
  type TransferDecoded EncodedWord = TransferDecodedEncodedWord
  transferEncodingName = to _encodedWordEncoding
  transferEncodedData = to _encodedWordText
  transferDecoded = to $ \a@(EncodedWord charset lang _ _) ->
    TransferDecodedEncodedWord charset lang <$> view transferDecodedBytes a
  transferEncode = transferEncodeEncodedWord


data TransferDecodedEncodedWord = TransferDecodedEncodedWord
  { _transDecWordCharset :: CI.CI B.ByteString
  , _transDecWordLanguage :: Maybe (CI.CI B.ByteString)
  , _transDecWordText :: B.ByteString
  }

-- | 'charsetEncode' uses UTF-8, but sets the charset to @us-ascii@
-- if the text only contains ASCII characters.  No language is set
-- upon encoding.
--
instance HasCharset TransferDecodedEncodedWord where
  type Decoded TransferDecodedEncodedWord = T.Text
  charsetName = to (pure . _transDecWordCharset)
  charsetData = to _transDecWordText
  charsetDecoded charsets = charsetText charsets

  charsetEncode s =
    let
      bs = T.encodeUtf8 s
      charset = if B.all (< 0x80) bs then "us-ascii" else "utf-8"
    in TransferDecodedEncodedWord charset Nothing bs

-- NOTE: may not be > 75 chars long
--
-- NOTE: DOES NOT PARSE THE LEADING "=?"
--
encodedWord :: Parser EncodedWord
encodedWord =
  EncodedWord
  <$> ci token
  <*> optional (char8 '*' *> ci token)
  <*> (qmark *> ci token)
  <*> (qmark *> encodedText <* qmark <* eq)
  where
    eq = char8 '='
    qmark = char8 '?'
    token = takeWhile1 (\c -> c >= 33 && c <= 126 && notInClass "()<>@,;:\\\"/[]?.=*" c)

    -- any printable ascii char other than ? or SPACE
    encodedText = takeWhile1 (\c -> (c >= 33 && c < 63) || (c > 63 && c <= 127))

serialiseEncodedWord :: EncodedWord -> B.ByteString
serialiseEncodedWord = L.toStrict . Builder.toLazyByteString . buildEncodedWord

buildEncodedWord :: EncodedWord -> Builder.Builder
buildEncodedWord (EncodedWord charset lang enc s) =
  "=?" <> Builder.byteString (CI.original charset)
  <> maybe "" (\l -> "*" <> Builder.byteString (CI.original l)) lang
  <> "?" <> Builder.byteString (CI.original enc)
  <> "?" <> Builder.byteString s <> "?="


transferEncodeEncodedWord :: TransferDecodedEncodedWord -> EncodedWord
transferEncodeEncodedWord (TransferDecodedEncodedWord charset lang s) =
  let (enc, p) = fromMaybe ("Q", q) (chooseEncodedWordEncoding s)
  in EncodedWord charset lang enc (review (clonePrism p) s)

-- | RFC 2047 and RFC 2231 define the /encoded-words/ mechanism for
-- embedding non-ASCII data in headers.  This function locates
-- encoded-words and decodes them.
--
-- @
-- λ> T.putStrLn $ decodeEncodedWords defaultCharsets "hello =?utf-8?B?5LiW55WM?=!"
-- hello 世界!
-- @
--
-- If parsing fails or the encoding is unrecognised the encoded-word
-- is left unchanged in the result.
--
-- @
-- λ> T.putStrLn $ decodeEncodedWords defaultCharsets "=?utf-8?B?bogus?="
-- =?utf-8?B?bogus?=
--
-- λ> T.putStrLn $ decodeEncodedWords defaultCharsets "=?utf-8?X?unrecognised_encoding?="
-- =?utf-8?X?unrecognised_encoding?=
-- @
--
-- Language specification is supported (the datum is discarded).
--
-- @
-- λ> T.putStrLn $ decodeEncodedWords defaultCharsets "=?utf-8*es?Q?hola_mundo!?="
-- hola mundo!
-- @
--
-- Whitespace between two encoded words is ignored (see RFC 2047 6.2)
--
-- @
-- λ> T.putStrLn $ decodeEncodedWords defaultCharsets "=?utf-8?B?55Sw?= =?utf-8?B?55Sw?="
-- 田田
-- @
--
-- A multi-byte character split across two adjacent encoded-words
-- with the same charset is decoded (although RFC 2047 forbids it)
--
-- @
-- λ> T.putStrLn $ decodeEncodedWords defaultCharsets "=?utf-8?Q?=C3?= =?utf-8?Q?=A9?="
-- é
-- @
--
decodeEncodedWords :: CharsetLookup -> B.ByteString -> T.Text
decodeEncodedWords charsets s =
  either (const (decodeLenient s)) decodeTokens (parseOnly tokens s)
  where
    tokens :: Parser [Either B.ByteString EncodedWord]
    tokens =
      liftA2 (:) (Left <$> takeTillString "=?") more
      <|> ((:[]) . Left <$> takeByteString)
    more =
      liftA2 (:) (Right <$> encodedWord) evenMore
      <|> liftA2 (:) (pure (Left "=?")) tokens
    evenMore =
      liftA2 (:) (Right <$ takeWhile1 isWsp <* "=?" <*> encodedWord) evenMore
      <|> tokens

    -- An empty clear-text chunk sits between two encoded-words written
    -- with no white space between them; drop it so they can be joined.
    decodeTokens =
      foldMap conv . groupBy joinable . filter (either (not . B.null) (const True))
    conv ts = case partitionEithers ts of
      (cleartext, []) -> foldMap decodeLenient cleartext
      (_, ws) -> decodeEncodedWordRun charsets ws

    -- Some producers split a multi-byte character across two adjacent
    -- encoded-words (RFC 2047 section 5 forbids it, but it happens).
    -- Join adjacent words that have the same charset, so they are
    -- charset-decoded together.  Stateful charsets (ISO-2022-*, UTF-7,
    -- HZ) are not joined: each word carries its own escape sequences,
    -- and decoders reject the redundant ones in the joined data.
    joinable (Right w) (Right w') =
      _encodedWordCharset w == _encodedWordCharset w'
      && not (stateful (CI.foldedCase (_encodedWordCharset w)))
    joinable _ _ = False
    stateful name =
      "iso-2022-" `B.isPrefixOf` name || name `elem` ["utf-7", "hz-gb-2312"]

-- | Decode adjacent encoded-words that have the same charset as one
-- piece of text.  If any of them cannot be transfer-decoded, or the
-- charset decoding fails, decode them one by one instead.
decodeEncodedWordRun :: CharsetLookup -> [EncodedWord] -> T.Text
decodeEncodedWordRun charsets ws = case ws of
  (EncodedWord charset lang _ _ : _ : _) ->
    either
      (const (foldMap (decodeEncodedWord charsets) ws) :: EncodingError -> T.Text)
      id
      ( traverse (fmap _transDecWordText . view transferDecoded) ws
        >>= view (charsetDecoded charsets)
              . TransferDecodedEncodedWord charset lang . mconcat )
  _ -> foldMap (decodeEncodedWord charsets) ws

-- | Decode an 'EncodedWord'.  If transfer or charset decoding fails,
-- returns the serialised encoded word.
decodeEncodedWord :: CharsetLookup -> EncodedWord -> T.Text
decodeEncodedWord charsets w =
  either
    (decodeLenient . const (serialiseEncodedWord w) :: EncodingError -> T.Text)
    id
    (view transferDecoded w >>= view (charsetDecoded charsets))

-- | This function encodes necessary parts of some text
--
-- Currently turns the whole text into a single encoded word, if necessary.
encodeEncodedWords :: T.Text -> B.ByteString
encodeEncodedWords t = maybe utf8 (const ew) (chooseEncodedWordEncoding utf8)
  where
    ew = B.intercalate " " $ fmap encOrNot $ addSpaces =<< groupedWords
    encOrNot (Nothing, s) = s
    encOrNot (Just (enc, p), s) = serialiseEncodedWord $
      EncodedWord "utf-8" Nothing enc (review (clonePrism p) s)
    addSpaces (h :| tl)
      | isJust (fst h)  = h : (fmap . fmap) (" " <>) tl
      | otherwise       = h : tl
    groupedWords = groupWith (isJust . fst) wordsWithEnc
    wordsWithEnc = fmap addEncoding $ B.split 32 $ utf8
    addEncoding s = (chooseEncodedWordEncoding s, s)
    utf8 = T.encodeUtf8 t

chooseEncodedWordEncoding :: B.ByteString -> Maybe (TransferEncodingName, TransferEncoding)
chooseEncodedWordEncoding s
  | not doEnc = Nothing
  | nQP < nB64 = Just ("Q", q)
  | otherwise = Just ("B", b)
  where
    -- https://tools.ietf.org/html/rfc5322#section-3.5 'text'
    needEnc c = c > 127 || c == 0
    qpBytes c
      | encodingRequiredNonEOL Q c = 3
      | otherwise = 1
    (Any doEnc, Sum nQP) = foldMapOf bytes (\c -> (Any (needEnc c), Sum (qpBytes c))) s
    nB64 = ((B.length s + 2) `div` 3) * 4
