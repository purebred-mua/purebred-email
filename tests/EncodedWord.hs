-- This file is part of purebred-email
-- Copyright (C) 2020  Stephen Paul Weber and Fraser Tweedale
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

module EncodedWord where

import Data.MIME.Charset
import Data.MIME.EncodedWord

import Test.Tasty
import Test.Tasty.Hedgehog
import Test.Tasty.HUnit (testCase, (@?=))
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range

properties :: TestTree
properties = testGroup "encoded-words"
  [ localOption (HedgehogTestLimit (Just 1000)) $
      testProperty "encodeEncodedWords roundtrip" prop_roundtrip
  , testCase "multi-byte character split across encoded-words" $ do
      decode "=?UTF-8?Q?=C3?= =?UTF-8?Q?=A9?=" @?= "\233"
      decode "=?UTF-8?Q?=C3?==?utf-8?Q?=A9?=" @?= "\233"
      decode "=?UTF-8?B?8J+Y?=  =?UTF-8?Q?=80_ok?=" @?= "\128512 ok"
      decode "=?UTF-16BE?B?2D0=?= =?UTF-16BE?B?3gA=?=" @?= "\128512"
  , testCase "encoded-words with different charsets are decoded separately" $
      decode "=?UTF-8?Q?a=C3=A9?= =?ISO-8859-1?Q?=E9?=" @?= "a\233\233"
  , testCase "undecodable encoded-word is kept when joining" $
      decode "=?UTF-8?B?bogus?= =?UTF-8?B?w6k=?=" @?= "=?UTF-8?B?bogus?=\233"
  ]
  where
    decode = decodeEncodedWords defaultCharsets

prop_roundtrip :: Property
prop_roundtrip = property $ do
  t <- forAll $ Gen.text (Range.linear 0 1000) Gen.unicode
  decodeEncodedWords defaultCharsets (encodeEncodedWords t) === t
