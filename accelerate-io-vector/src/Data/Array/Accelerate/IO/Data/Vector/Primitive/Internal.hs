{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- |
-- Module      : Data.Array.Accelerate.IO.Data.Vector.Primitive.Internal
-- Copyright   : [2017..2020] The Accelerate Team
-- License     : BSD3
--
-- Maintainer  : Trevor L. McDonell <trevor.mcdonell@gmail.com>
-- Stability   : experimental
-- Portability : non-portable (GHC extensions)
--

module Data.Array.Accelerate.IO.Data.Vector.Primitive.Internal
  where

import Data.Vector.Primitive
import Data.Array.Byte

import Data.Array.Accelerate.Array.Buffer
import Data.Array.Accelerate.Representation.Elt
import Data.Array.Accelerate.Type

import Foreign.ForeignPtr
import System.IO.Unsafe

import GHC.Exts
import GHC.IO (IO(..))


-- Convert a primitive vector into a unique array
--
{-# INLINE bufferOfVector #-}
bufferOfVector :: forall a. ScalarType a -> Vector a -> Buffer a
bufferOfVector tp (Vector offset n (ByteArray ba#)) =
  unsafePerformIO $ do
    let sz = scalarTypeSize tp
    let !(I# byteSize#) = sz * n
    let !(I# byteOffset#) = offset * n
    MutableBuffer newFptr <- newBuffer tp n
    -- Copy contents of ByteArray# to newly allocated buffer
    withForeignPtr newFptr $ \(Ptr newPtr#) ->
      IO $ \s -> (# copyByteArrayToAddr# ba# byteOffset# newPtr# byteSize# s, () #)
    return $ Buffer newFptr

-- Convert a unique array into a primitive vector
--
{-# INLINE vectorOfBuffer #-}
vectorOfBuffer :: forall a. ScalarType a -> Int -> Buffer a -> Vector a
vectorOfBuffer tp n (Buffer fptr) =
  unsafePerformIO $ do
    let sz = scalarTypeSize tp
    let !(I# byteSize#) = sz * n
    MutableByteArray mba# <- newByteArray byteSize#
    withForeignPtr fptr $ \(Ptr addr#) ->
      IO $ \s -> (# copyAddrToByteArray# addr# mba# 0# byteSize# s, () #)
    ba <- unsafeFreezeByteArray mba#
    return $ Vector 0 n ba

newByteArray :: Int# -> IO (MutableByteArray RealWorld)
newByteArray size# = IO $ \s -> case newByteArray# size# s of
  (# s', mba# #) -> (# s', MutableByteArray mba# #)

unsafeFreezeByteArray :: MutableByteArray# RealWorld -> IO ByteArray
unsafeFreezeByteArray mba# = IO $ \s -> case unsafeFreezeByteArray# mba# s of
  (# s', ba# #) -> (# s', ByteArray ba# #)
