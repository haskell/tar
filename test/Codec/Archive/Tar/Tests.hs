-- |
-- Module      :  Codec.Archive.Tar.Tests
-- Copyright   :  (c) 2007 Bjorn Bringert,
--                    2008 Andrea Vezzosi,
--                    2008-2012 Duncan Coutts
-- License     :  BSD3
--
-- Maintainer  :  duncan@community.haskell.org
-- Portability :  portable
--
module Codec.Archive.Tar.Tests (
  prop_write_read_ustar,
  prop_write_read_gnu,
  prop_write_read_v7,
  prop_large_filesize,
  unit_longlink_utf8_roundtrip,
  ) where

import Codec.Archive.Tar
import Codec.Archive.Tar.LongNames (encodeLongNames)
import Codec.Archive.Tar.Types
import Codec.Archive.Tar.Types.Tests
import qualified Codec.Archive.Tar.Write as Write
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import Prelude hiding (read)
import Test.Tasty.QuickCheck

prop_write_read_ustar :: [Entry] -> Property
prop_write_read_ustar entries =
    foldr Next Done entries' === read (write entries')
  where
    entries' = filter ((== UstarFormat) . entryFormat) entries

prop_write_read_gnu :: [Entry] -> Property
prop_write_read_gnu entries =
    foldr Next Done entries' === read (write entries')
  where
    entries' = filter ((== GnuFormat) . entryFormat) entries

prop_write_read_v7 :: [Entry] -> Property
prop_write_read_v7 entries =
    foldr Next Done entries' === read (write entries')
  where
    entries' = map limitToV7FormatCompat $ filter ((== V7Format) . entryFormat) entries

prop_large_filesize :: Word -> Property
prop_large_filesize n = case toTarPath False "Large.file" of
  Left{} -> property False
  Right fn -> case read tar of
    Next entry' _ -> case entryContent entry' of
      NormalFile _ sz' -> sz === sz'
      _ -> property False
    _ -> property False
    where
      sz = fromIntegral $ n * 1024 * 1024 * 128
      entry = simpleEntry fn (NormalFile (BL.replicate sz 42) sz)
      -- Trim the tail so it does not blow up RAM
      tar = BL.take 2048 $ write [entry]

unit_longlink_utf8_roundtrip :: Property
unit_longlink_utf8_roundtrip = once $
  let -- 60 chars, 120 UTF-8 bytes (> 100 byte USTAR limit despite <= 100 chars)
      utf8Path = replicate 60 '\x00e9'
      utf8Target = replicate 55 '\x00e9'
      longFileRaw = Write.writeEntry (longLinkEntry utf8Path)
      longSymRaw = Write.writeEntry (longSymLinkEntry utf8Target)
      archive = write $
        encodeLongNames (fileEntry utf8Path (BLC.pack "hello"))
        ++ encodeLongNames (symlinkEntry utf8Path utf8Target)
      decoded = foldEntries (\e acc -> fmap (e :) acc) (Right []) Left
                  (decodeLongNames (read archive))
   in counterexample ("longFileRaw len = " ++ show (BL.length longFileRaw))
        (BL.length longFileRaw `mod` 512 === 0)
      .&&. counterexample ("longSymRaw len = " ++ show (BL.length longSymRaw))
        (BL.length longSymRaw `mod` 512 === 0)
      .&&. (toLinkTarget utf8Target === Nothing)
      .&&. case toTarPath' utf8Path of
        FileNameTooLong{} -> property True
        other -> counterexample ("expected FileNameTooLong, got " ++ show (fromTarPathToPosixPath <$> case other of FileNameOK tp -> Just tp; _ -> Nothing)) (property False)
      .&&. case decoded of
        Right [e1, e2] ->
          entryTarPath e1 === utf8Path
          .&&. entryContent e1 === NormalFile (BLC.pack "hello") 5
          .&&. entryTarPath e2 === utf8Path
          .&&. entryContent e2 === SymbolicLink utf8Target
        Right es -> counterexample ("unexpected entry count: " ++ show (length es)) (property False)
        Left err -> counterexample ("decode error: " ++ show err) (property False)
