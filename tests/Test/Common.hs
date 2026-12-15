{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Common (
  module X,
  QC (..),
  genByteArray,
  genByteString,
  genLazyByteString,
  genShortByteString,
) where

import Data.Array.Byte (ByteArray (..))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.ByteString.Short.Internal as SBS (ShortByteString (..))
import Data.Primitive.Array (Array)
import Data.Primitive.PrimArray (PrimArray (..), primArrayFromList)
import Data.Primitive.Types (Prim)
import qualified Data.Text as T
import qualified Data.Vector.Generic as VG (fromList)
import qualified Data.Vector.Primitive as VP (Vector (..), drop)
import qualified Data.Vector.Storable as VS (Storable, Vector, drop)
import GHC.Exts (fromList)
import Test.Hspec as X
import Test.Hspec.QuickCheck as X
import Test.QuickCheck as X
import Test.QuickCheck.Gen (Gen (MkGen))
#if MIN_VERSION_random(1,3,0)
import System.Random (
  uniformByteArray,
  )
import System.Random.Stateful (
  StatefulGen (..),
  runStateGen_,
  uniformByteStringM,
  uniformShortByteStringM,
 )
#else
import Data.MemPack.Buffer (byteArrayFromShortByteString)
import System.Random.Stateful (
  StatefulGen (..),
  runStateGen_,
  uniformByteStringM,
 )
#endif
#if MIN_VERSION_primitive(0,8,0)
#if !MIN_VERSION_random(1,3,0)
import Control.Monad.ST (runST)
import Data.Primitive.ByteArray (copyByteArray, newPinnedByteArray, unsafeFreezeByteArray)
#endif
#else
import qualified Data.Primitive.ByteArray as Prim
#endif

data QC = QC

instance StatefulGen QC Gen where
  uniformWord32 QC = MkGen (\r _n -> runStateGen_ r uniformWord32)
  {-# INLINE uniformWord32 #-}
  uniformWord64 QC = MkGen (\r _n -> runStateGen_ r uniformWord64)
  {-# INLINE uniformWord64 #-}
#if MIN_VERSION_random(1,3,0)
  uniformByteArrayM pinned k QC =
    MkGen (\r _n -> runStateGen_ r (uniformByteArrayM pinned k))
  {-# INLINE uniformByteArrayM #-}
#else
  uniformShortByteString k QC =
    MkGen (\r _n -> runStateGen_ r (uniformShortByteString k))
  {-# INLINE uniformShortByteString #-}
#endif

#if !MIN_VERSION_QuickCheck(2,17,0)
instance Arbitrary ByteArray where
  arbitrary = genByteArray . getNonNegative =<< arbitrary
#endif

#if !MIN_VERSION_primitive(0,8,0)
instance Arbitrary Prim.ByteArray where
  arbitrary = do
    ByteArray ba <- genByteArray . getNonNegative =<< arbitrary
    pure $ Prim.ByteArray ba
#endif

instance Arbitrary ByteString where
  arbitrary = genByteString . getNonNegative =<< arbitrary

instance Arbitrary SBS.ShortByteString where
  arbitrary = genShortByteString . getNonNegative =<< arbitrary

instance Arbitrary BSL.ByteString where
  arbitrary = genLazyByteString . getNonNegative =<< arbitrary

instance Arbitrary T.Text where
  arbitrary = T.pack <$> arbitrary

instance (Prim a, Arbitrary a) => Arbitrary (PrimArray a) where
  arbitrary = primArrayFromList <$> arbitrary

instance Arbitrary a => Arbitrary (Array a) where
  arbitrary = fromList <$> arbitrary

instance (Prim a, Arbitrary a) => Arbitrary (VP.Vector a) where
  arbitrary = do
    v <- VG.fromList <$> arbitrary
    frequency [(5, pure v), (5, flip VP.drop v . getNonNegative <$> arbitrary)]

instance (VS.Storable a, Arbitrary a) => Arbitrary (VS.Vector a) where
  arbitrary = do
    v <- VG.fromList <$> arbitrary
    frequency [(5, pure v), (5, flip VS.drop v . getNonNegative <$> arbitrary)]

-- | This is an efficient `ByteArray` generator, that produces both pinned and unpinned arrays.
genByteArray :: Int -> Gen ByteArray
#if MIN_VERSION_random(1,3,0)
genByteArray n = do
  isPinned <- arbitrary
  MkGen $ \r _ -> fst $ uniformByteArray isPinned n r
#else
#if MIN_VERSION_primitive(0,8,0)
genByteArray n = do
  alternate <- elements [id, toPinned]
  alternate . byteArrayFromShortByteString <$> genShortByteString n
  where
    toPinned :: ByteArray -> ByteArray
    toPinned ba = runST $ do
      mba <- newPinnedByteArray n
      copyByteArray mba 0 ba 0 n
      unsafeFreezeByteArray mba
#else
genByteArray n = byteArrayFromShortByteString <$> genShortByteString n
#endif
#endif

-- | This is an efficient `ByteString` generator, that also exercises sliced representation
genByteString :: Int -> Gen BS.ByteString
genByteString n = do
  beforeSlice <- choose (0, 16)
  afterSlice <- choose (0, 16)
  BS.take n . BS.drop beforeSlice
    <$> MkGen (\r _ -> runStateGen_ r $ uniformByteStringM (beforeSlice + n + afterSlice))

-- | This is an efficient lazy `ByteString` generator, that produces many small chunks
genLazyByteString :: Int -> Gen BSL.ByteString
genLazyByteString = go []
  where
    go !acc k
      | k <= 0 = pure (BSL.fromChunks acc)
      | otherwise = do
          c <- choose (1, k)
          chunk <- genByteString c
          go (chunk : acc) (k - c)

genShortByteString :: Int -> Gen SBS.ShortByteString
#if MIN_VERSION_random(1,3,0)
genShortByteString n = MkGen $ \r _ -> runStateGen_ r $ uniformShortByteStringM n
#else
genShortByteString n = MkGen $ \r _ -> runStateGen_ r $ uniformShortByteString n
#endif
