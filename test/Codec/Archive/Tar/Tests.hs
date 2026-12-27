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
  unit_pax_path_and_linkpath,
  ) where

import Codec.Archive.Tar
import Codec.Archive.Tar.LongNames (DecodeLongNamesError(..))
import Codec.Archive.Tar.Types
import Codec.Archive.Tar.Types.Tests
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

unit_pax_path_and_linkpath :: Property
unit_pax_path_and_linkpath = once $
  let shortP = either error id (toTarPath False "trunc")
      shortT = maybe (error "bad link target") id (toLinkTarget "t")
      paxData = BLC.pack "18 path=long/name\n24 linkpath=long/target\n"
      pax = simpleEntry shortP (OtherEntryType 'x' paxData (BL.length paxData))
      sym = symlinkEntry shortP shortT
      -- Single PAX header containing both path and linkpath applies both.
      decodedBoth = decodeLongNames (Next pax (Next sym Done) :: Entries ())
      -- Duplicate PAX path after an 'L' entry still fails with TwoTypeLEntries.
      dupPath = decodeLongNames (Next (longLinkEntry "first") (Next pax (Next sym Done)) :: Entries ())
      -- Duplicate PAX linkpath after a 'K' entry still fails with TwoTypeKEntries.
      dupLink = decodeLongNames (Next (longSymLinkEntry "first") (Next pax (Next sym Done)) :: Entries ())
   in (case decodedBoth of
        Next e Done ->
          entryTarPath e === "long/name"
          .&&. entryContent e === SymbolicLink "long/target"
        _ -> counterexample "expected single decoded symlink entry" (property False))
      .&&. (case dupPath of
        Fail (Right TwoTypeLEntries) -> property True
        _ -> counterexample "expected TwoTypeLEntries" (property False))
      .&&. (case dupLink of
        Fail (Right TwoTypeKEntries) -> property True
        _ -> counterexample "expected TwoTypeKEntries" (property False))
