{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}

-- |
-- Module      : Data.MemPack.Buffer
-- Copyright   : (c) Alexey Kuleshevich 2024-2026
-- License     : BSD3
-- Maintainer  : Alexey Kuleshevich <alexey@kuleshevi.ch>
-- Stability   : experimental
-- Portability : non-portable
module Data.MemPack.Buffer (
  Buffer (..),
  newMutableByteArray,
  freezeMutableByteArray,
  withPtrByteStringST,
  withAddrByteStringST,
  withForeignPtrST,
  pinnedByteArrayToByteString,
  pinnedByteArrayToForeignPtr,
  byteArrayToShortByteString,
  byteArrayFromShortByteString,
)
where

import Data.Array.Byte
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BS
import qualified Data.ByteString.Short.Internal as SBS
import Data.Primitive.PrimArray (PrimArray (..))
import Data.Word (Word8)
import GHC.Exts
import GHC.ForeignPtr
import GHC.ST
import GHC.TypeLits (ErrorMessage (..), TypeError)
#if !MIN_VERSION_primitive(0,8,0)
import qualified Data.Primitive.ByteArray as Prim (ByteArray(..))
#endif
import qualified Data.Vector.Primitive as VP (Vector (..))
import qualified Data.Vector.Storable as VS (
  Vector,
  length,
  unsafeFromForeignPtr0,
  unsafeToForeignPtr0,
 )

-- | Immutable memory buffer.
--
-- __Important__ - Pointer backed buffers should provide `bufferST` for instance implementation,
-- instead of `buffer` and set @BufferHasToBePinned b = True@
class Buffer b where
  -- | Type family that indicates whether buffer must be backed by pinned memory or not.
  --
  -- @since 0.2.2
  type BufferHasToBePinned b :: Bool

  type BufferHasToBePinned b = 'False
  {-# MINIMAL bufferByteCount, (buffer | bufferST), mkBuffer #-}

  -- | Number of accessible bytes in the buffer.
  bufferByteCount :: b -> Int

  -- | Use one of the two supplied functions to access memory of the buffer:
  buffer ::
    -- | A type that contains the actual buffer that will be accessed
    b ->
    -- | In case when a buffer is backed by a `ByteArray#` it will be accessed as such with an
    -- offset from the beginning of the ByteArray
    (ByteArray# -> Int# -> a) ->
    -- | In case when a buffer is backed by a pointer or a pinned `ByteArray#` it can be accessed as
    -- an `Addr#`. No offset is necessary here, since same effect can be achieved with pointer
    -- arithmetic.
    (Addr# -> a) ->
    a
  buffer b f g = runST $ bufferST b (\ba# i# -> pure $! f ba# i#) (\addr# -> pure $! g addr#)
  {-# INLINE buffer #-}

  -- | Similar to `buffer`, but dedicated for `ST`/`IO` actions. It is important not to use `buffer`
  -- function with `ST` actions, since they could result in use-after-free for buffers backed by
  -- `ForeignPtr`, like `BS.ByteString` and `VS.Vector`.
  --
  -- * __Warning__ - It is important for the supplied actions to not produce bottom, i.e. runtime
  -- exceptions or infinite loops are not allowed within the body, otherwise memory corruption is
  -- possible.
  --
  -- @since 0.2.2
  bufferST ::
    -- | A type that contains the actual buffer that will be accessed
    b ->
    -- | In case when a buffer is backed by a `ByteArray#` it will be accessed as such with an
    -- offset from the beginning of the ByteArray
    (ByteArray# -> Int# -> ST s a) ->
    -- | In case when a buffer is backed by a pointer or a pinned `ByteArray#` it can be accessed as
    -- an `Addr#`. No offset is necessary here, since same effect can be achieved with pointer
    -- arithmetic.
    (Addr# -> ST s a) ->
    ST s a
  default bufferST ::
    DefaultBufferST (BufferHasToBePinned b) =>
    b ->
    (ByteArray# -> Int# -> ST s a) ->
    (Addr# -> ST s a) ->
    ST s a
  bufferST = buffer
    where
      -- Workaround `-Wredundant-constraints`, the constraint only exists to reject pinned buffers
      _ = defaultBufferSTProxy# (proxy# :: Proxy# (BufferHasToBePinned b))
  {-# INLINE bufferST #-}

  -- | Construct a buffer from `ByteArray#`. Pinnedness of the supplied array must match the one set
  -- by `BufferHasToBePinned` for @b@.
  --
  -- @since 0.2.0
  mkBuffer :: ByteArray# -> b

  -- | /__Note__/ - in the next major version of `mempack` this will become a standalone
  -- function, instead of being part of the type class. Make sure to switch to using associated
  -- `BufferHasToBePinned` type family instead for future compatibility.
  --
  -- @since 0.2.0
  bufferHasToBePinned :: Bool
  default bufferHasToBePinned :: IsBool (BufferHasToBePinned b) => Bool
  bufferHasToBePinned =
    case sBoolProxy# (proxy# :: Proxy# (BufferHasToBePinned b)) of
      STrue -> True
      SFalse -> False

-- | Default `bufferST` is only safe for buffers that are not backed by pointers
class DefaultBufferST (pinned :: Bool) where
  defaultBufferSTProxy# :: Proxy# pinned -> ()

instance DefaultBufferST 'False where
  defaultBufferSTProxy# _ = ()

instance
  TypeError
    ( 'Text "Buffers with BufferHasToBePinned set to 'True must implement bufferST,"
        ':$$: 'Text "because the default one does not keep pointer backed memory alive."
    ) =>
  DefaultBufferST 'True
  where
  defaultBufferSTProxy# _ = ()

data SBool (b :: Bool) where
  STrue :: SBool 'True
  SFalse :: SBool 'False

class IsBool (b :: Bool) where
  sBoolProxy# :: Proxy# b -> SBool b

instance IsBool 'True where
  sBoolProxy# _ = STrue

instance IsBool 'False where
  sBoolProxy# _ = SFalse

instance Buffer ByteArray where
  bufferByteCount (ByteArray ba#) = I# (sizeofByteArray# ba#)
  {-# INLINE bufferByteCount #-}
  buffer (ByteArray ba#) f _ = f ba# 0#
  {-# INLINE buffer #-}
  mkBuffer ba# = ByteArray ba#
  {-# INLINE mkBuffer #-}

#if !MIN_VERSION_primitive(0,8,0)
instance Buffer Prim.ByteArray where
  bufferByteCount (Prim.ByteArray ba#) = I# (sizeofByteArray# ba#)
  {-# INLINE bufferByteCount #-}
  buffer (Prim.ByteArray ba#) f _ = f ba# 0#
  {-# INLINE buffer #-}
  mkBuffer ba# = Prim.ByteArray ba#
  {-# INLINE mkBuffer #-}
#endif

instance Buffer SBS.ShortByteString where
  bufferByteCount = SBS.length
  {-# INLINE bufferByteCount #-}
  buffer (SBS.SBS ba#) f _ = f ba# 0#
  {-# INLINE buffer #-}
  mkBuffer ba# = SBS.SBS ba#
  {-# INLINE mkBuffer #-}

instance Buffer BS.ByteString where
  type BufferHasToBePinned BS.ByteString = 'True
  bufferByteCount = BS.length
  {-# INLINE bufferByteCount #-}
  bufferST bs _f g = withAddrByteStringST bs g
  {-# INLINE bufferST #-}
  mkBuffer ba# = pinnedByteArrayToByteString (ByteArray ba#)
  {-# INLINE mkBuffer #-}

instance Buffer (PrimArray Word8) where
  bufferByteCount (PrimArray ba#) = I# (sizeofByteArray# ba#)
  {-# INLINE bufferByteCount #-}
  buffer (PrimArray ba#) f _ = f ba# 0#
  {-# INLINE buffer #-}
  mkBuffer ba# = PrimArray ba#
  {-# INLINE mkBuffer #-}

instance Buffer (VP.Vector Word8) where
  bufferByteCount (VP.Vector _ len _) = len
  {-# INLINE bufferByteCount #-}
  buffer (VP.Vector (I# off#) _ ba) f = buffer ba (\ba# _ -> f ba# off#)
  {-# INLINE buffer #-}
  mkBuffer ba# =
    let ba = mkBuffer ba#
     in VP.Vector 0 (bufferByteCount ba) ba
  {-# INLINE mkBuffer #-}

instance Buffer (VS.Vector Word8) where
  type BufferHasToBePinned (VS.Vector Word8) = 'True
  bufferByteCount = VS.length
  {-# INLINE bufferByteCount #-}
  bufferST v _f g = withForeignPtrST (fst $ VS.unsafeToForeignPtr0 v) g
  {-# INLINE bufferST #-}
  mkBuffer ba# =
    VS.unsafeFromForeignPtr0 (pinnedByteArrayToForeignPtr ba#) (I# (sizeofByteArray# ba#))
  {-# INLINE mkBuffer #-}

-- | Allocate a new uninitialized `MutableByteArray`.
--
-- * __Warning__ - Memory allocated might contain random garbage and must be fully overwritten.
--
-- __⚠__ - Violation of the above rule could lead non-determinism and breakage of referential
-- transparency.
--
-- @since 0.1.0
newMutableByteArray ::
  -- | Should the mutable array be allocated as pinned or not
  Bool ->
  -- | Size of the mutable array in number of bytes.
  Int ->
  ST s (MutableByteArray s)
newMutableByteArray isPinned (I# len#) =
  ST $ \s# -> case (if isPinned then newPinnedByteArray# else newByteArray#) len# s# of
    (# s'#, mba# #) -> (# s'#, MutableByteArray mba# #)
{-# NOINLINE newMutableByteArray #-}

{-# RULES
"newMutableByteArray/Pinned" forall i. newMutableByteArray True i = newPinnedMutableByteArray i
"newMutableByteArray/Unpinned" forall i. newMutableByteArray False i = newUnpinnedMutableByteArray i
  #-}

newPinnedMutableByteArray ::
  -- | Size of the mutable array in number of bytes.
  Int ->
  ST s (MutableByteArray s)
newPinnedMutableByteArray (I# len#) =
  ST $ \s# -> case newPinnedByteArray# len# s# of
    (# s'#, mba# #) -> (# s'#, MutableByteArray mba# #)
{-# INLINE newPinnedMutableByteArray #-}

newUnpinnedMutableByteArray ::
  -- | Size of the mutable array in number of bytes.
  Int ->
  ST s (MutableByteArray s)
newUnpinnedMutableByteArray (I# len#) =
  ST $ \s# -> case newByteArray# len# s# of
    (# s'#, mba# #) -> (# s'#, MutableByteArray mba# #)
{-# INLINE newUnpinnedMutableByteArray #-}

-- | /O(1)/ - Cast a `MutableByteArray` to an immutable `ByteArray` without copy.
--
-- * __Warning__ - Source mutable array must not be mutated, after this action.
--
-- __⚠__ - Violation of the above rule could potentially lead to corrupt memory and segfaults.
--
-- @since 0.1.0
freezeMutableByteArray :: MutableByteArray d -> ST d ByteArray
freezeMutableByteArray (MutableByteArray mba#) =
  ST $ \s# -> case unsafeFreezeByteArray# mba# s# of
    (# s'#, ba# #) -> (# s'#, ByteArray ba# #)
{-# INLINE freezeMutableByteArray #-}

-- | Run ST action on the underlying `Ptr` that points to the beginning of the `ByteString`
-- buffer. It is ok to use ByteString withing ST, as long as underlying pointer is never mutated or
-- returned from the supplied action.
--
-- * __Warning__ - It is important for the supplied action to not produce bottom, i.e. runtime
-- exceptions or infinite loops are not allowed within its body.
--
-- __⚠__ - Violation of the above rule could potentially lead to corrupt memory and segfaults.
--
-- @since 0.1.0
withPtrByteStringST :: BS.ByteString -> (Ptr a -> ST s b) -> ST s b
withPtrByteStringST bs f = withAddrByteStringST bs $ \addr# -> f (Ptr addr#)
{-# INLINE withPtrByteStringST #-}

-- | Same as `withPtrByteStringST`, except the supplied action expects an `Addr#` instead of a
-- `Ptr`.
--
-- __⚠__ - Violation of the rule from `withPtrByteStringST` could potentially lead to corrupt memory
-- and segfaults.
--
-- @since 0.2.0
withAddrByteStringST :: BS.ByteString -> (Addr# -> ST s b) -> ST s b
#if MIN_VERSION_bytestring(0,11,0)
withAddrByteStringST (BS.BS fp _) = withForeignPtrST fp
#else
withAddrByteStringST (BS.PS fp offset _) = withForeignPtrST (fp `plusForeignPtr` offset)
#endif
{-# INLINE withAddrByteStringST #-}

-- | Run an `ST` action on the underlying `Ptr` that points to the beginning of the `ByteString`
-- buffer. It is ok to use ByteString withing ST, as long as underlying pointer is never mutated or
-- returned from the supplied action.
--
-- * __Warning__ - It is important for the memory that backs the underlying `ForeignPtr` to not be
-- mutated outside of the `ST` monad that this action operates in, which is only allowed if it was
-- allocated in this execution of the `ST` monad.
--
-- * __Warning__ - It is important for the memory that backs the underlying `ForeignPtr` to not be
-- mutated at all if `ForeignPtr` was not allocated within the `ST` monad that this action operates
-- in.
--
-- * __Warning__ - It is important for the supplied action to not produce bottom, i.e. runtime
-- exceptions or infinite loops are not allowed within its body.
--
-- __⚠__ - Violation of the above rules could potentially lead to corrupt memory and segfaults.
--
-- @since 0.2.0
withForeignPtrST :: ForeignPtr a -> (Addr# -> ST s b) -> ST s b
withForeignPtrST (ForeignPtr addr# ptrContents) f = do
  !r <- f addr#
  -- It is safe to use `touch#` within ST, so using `unsafeCoerce#` here is totally OK
  ST $ \s# -> (# unsafeCoerce# (touch# ptrContents (unsafeCoerce# s#)), () #)
  pure r
{-# INLINE withForeignPtrST #-}

-- | /O(1)/ - Convert a pinned `ByteArray` to `BS.ByteString`.
--
-- * __Warning__ - There is no check that source `ByteArray` was allocated as pinned, so user of this
-- function must guarantee this invariant.
--
-- __⚠__ - Violation of the above rules could potentially lead to corrupt memory and segfaults.
--
-- @since 0.1.0
pinnedByteArrayToByteString :: ByteArray -> BS.ByteString
pinnedByteArrayToByteString (ByteArray ba#) =
  BS.PS (pinnedByteArrayToForeignPtr ba#) 0 (I# (sizeofByteArray# ba#))
{-# INLINE pinnedByteArrayToByteString #-}

-- | /O(1)/ - Convert a pinned `ByteArray#` to `ForeignPtr`.
--
-- * __Warning__ - There is no check that source `ByteArray#` was allocated as pinned, so user of this
-- function must guarantee this invariant.
--
-- __⚠__ - Violation of the above rules could potentially lead to corrupt memory and segfaults.
--
-- @since 0.1.0
pinnedByteArrayToForeignPtr :: ByteArray# -> ForeignPtr a
pinnedByteArrayToForeignPtr ba# =
  ForeignPtr (byteArrayContents# ba#) (PlainPtr (unsafeCoerce# ba#))
{-# INLINE pinnedByteArrayToForeignPtr #-}

-- | /O(1)/ - Convert `ByteArray` to `SBS.ShortByteString`
--
-- @since 0.1.0
byteArrayToShortByteString :: ByteArray -> SBS.ShortByteString
byteArrayToShortByteString (ByteArray ba#) = SBS.SBS ba#
{-# INLINE byteArrayToShortByteString #-}

-- | /O(1)/ - Inverse of `byteArrayToShortByteString`. Convert `SBS.ShortByteString` to  `ByteArray`
--
-- @since 0.1.0
byteArrayFromShortByteString :: SBS.ShortByteString -> ByteArray
byteArrayFromShortByteString (SBS.SBS ba#) = ByteArray ba#
{-# INLINE byteArrayFromShortByteString #-}
