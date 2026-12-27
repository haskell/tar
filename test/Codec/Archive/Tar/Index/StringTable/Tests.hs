module Codec.Archive.Tar.Index.StringTable.Tests (
    prop_valid,
    prop_sorted,
    prop_finalise_unfinalise,
    prop_serialise_deserialise,
    prop_deserialiseV1,
    unit_deserialise_zero_lenArr,
    prop_serialiseSize,
 ) where

import Prelude hiding (lookup)
import Codec.Archive.Tar.Index.StringTable
import Test.Tasty.QuickCheck

import Data.List hiding (lookup, insert)
import qualified Data.Array.Unboxed as A
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Lazy   as LBS
import Data.ByteString.Builder          as BS
import Data.ByteString.Builder.Extra    as BS (byteStringCopy)

prop_valid :: [BS.ByteString] -> Property
prop_valid strs =
       conjoin (map lookupIndex (enumStrings tbl))
  .&&. conjoin (map indexLookup (enumIds tbl))

  where
    tbl :: StringTable Int
    tbl = construct strs

    lookupIndex :: BS.ByteString -> Property
    lookupIndex str = case lookup tbl str of
      Nothing -> property False
      Just ident -> index tbl ident === str

    indexLookup :: Int -> Property
    indexLookup ident = lookup tbl str === Just ident
      where str       = index tbl ident

-- this is important so we can use Map.fromAscList
prop_sorted :: [BS.ByteString] -> Property
prop_sorted strings = property $
    isSorted [ index' strs offsets ix
             | ix <- A.range (A.bounds ids) ]
  where
    _tbl :: StringTable Int
    _tbl@(StringTable strs offsets ids _ixs) = construct strings
    isSorted xs = and (zipWith (<) xs (drop 1 xs))

prop_finalise_unfinalise :: [BS.ByteString] -> Property
prop_finalise_unfinalise strs =
    builder === unfinalise (finalise builder)
  where
    builder :: StringTableBuilder Int
    builder = foldl' (\tbl s -> fst (insert s tbl)) empty strs

prop_serialise_deserialise :: [BS.ByteString] -> Property
prop_serialise_deserialise strs =
    Just (strtable, BS.empty) === (deserialiseV2
                                . LBS.toStrict . BS.toLazyByteString
                                . serialise) strtable
  where
    strtable :: StringTable Int
    strtable = construct strs

prop_deserialiseV1 :: [BS.ByteString] -> Property
prop_deserialiseV1 strs =
    case deserialiseV1 encodedV1 of
      Nothing -> counterexample "deserialiseV1 returned Nothing" (property False)
      Just (tbl'@(StringTable _ offs' ids' ixs'), rest) ->
        rest === BS.empty
        .&&. A.bounds ids' === (0, snd (A.bounds offs') - 1)
        .&&. A.bounds ixs' === A.bounds ids'
        .&&. conjoin
               [ lookup tbl' s === Just ident .&&. index tbl' ident === s
               | (ident, s) <- zip [0 :: Int ..] sortedUnique
               ]
  where
    sortedUnique = [ x | x : _ <- group (sort strs) ]
    strtable :: StringTable Int
    strtable@(StringTable sbytes offs _ _) = construct sortedUnique
    (_, ixEnd) = A.bounds offs
    encodedV1 = LBS.toStrict . BS.toLazyByteString $
      BS.word32BE (fromIntegral (BS.length sbytes))
      <> BS.word32BE (fromIntegral ixEnd + 1)
      <> BS.byteStringCopy sbytes
      <> foldr (\n r -> BS.word32BE n <> r) mempty (A.elems offs)

unit_deserialise_zero_lenArr :: Property
unit_deserialise_zero_lenArr = once $
  let zeroHeader = BS.pack [0, 0, 0, 0, 0, 0, 0, 0]
      zeroPadded = BS.pack (replicate 16 0)
   in (deserialiseV1 zeroHeader :: Maybe (StringTable Int, BS.ByteString)) === Nothing
      .&&. (deserialiseV2 zeroHeader :: Maybe (StringTable Int, BS.ByteString)) === Nothing
      .&&. (deserialiseV2 zeroPadded :: Maybe (StringTable Int, BS.ByteString)) === Nothing

prop_serialiseSize :: [BS.ByteString] -> Property
prop_serialiseSize strs =
    (fromIntegral . LBS.length . BS.toLazyByteString . serialise) strtable
 === serialiseSize strtable
  where
    strtable :: StringTable Int
    strtable = construct strs

enumStrings :: Enum id => StringTable id -> [BS.ByteString]
enumStrings (StringTable bs offsets _ _) =
  map (index' bs offsets) [lo .. hi - 1]
  where
    (lo, hi) = A.bounds offsets

enumIds :: Enum id => StringTable id -> [id]
enumIds (StringTable _ offsets _ _) =
  [toEnum (fromIntegral lo) .. toEnum (fromIntegral (hi - 1))]
  where
    (lo, hi) = A.bounds offsets
