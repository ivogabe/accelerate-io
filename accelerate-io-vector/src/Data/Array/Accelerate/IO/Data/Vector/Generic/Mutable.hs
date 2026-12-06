{-# LANGUAGE BangPatterns          #-}
{-# LANGUAGE CPP                   #-}
{-# LANGUAGE DeriveDataTypeable    #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE GADTs                 #-}
{-# LANGUAGE MagicHash             #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE StandaloneDeriving    #-}
{-# LANGUAGE TypeApplications      #-}
{-# LANGUAGE TypeSynonymInstances  #-}
-- |
-- Module      : Data.Array.Accelerate.IO.Data.Vector.Generic.Mutable
-- Copyright   : [2017..2020] The Accelerate Team
-- License     : BSD3
--
-- Maintainer  : Trevor L. McDonell <trevor.mcdonell@gmail.com>
-- Stability   : experimental
-- Portability : non-portable (GHC extensions)
--
-- This module provides instance for 'Data.Vector.Generic.Mutable.MVector', for
-- generic mutable vectors backed by Accelerate.
--
-- @since 0.1.0.0
--

module Data.Array.Accelerate.IO.Data.Vector.Generic.Mutable (
  MArray, MVector
) where

import Data.Array.Accelerate.Array.Buffer
import Data.Array.Accelerate.Lifetime
import Data.Array.Accelerate.Representation.Elt
import Data.Array.Accelerate.Representation.Type
import Data.Array.Accelerate.Sugar.Elt
import Data.Array.Accelerate.Sugar.Shape
import Data.Array.Accelerate.Type

import qualified Data.Vector.Generic.Mutable                        as V

import Control.Monad
import Control.Monad.Primitive
import Data.Typeable
import Foreign.Marshal.Utils
import Foreign.Storable
import Foreign.Ptr
import Prelude                                                      hiding ( length )

import GHC.Base
import GHC.ForeignPtr


-- | Dense, regular, mutable, multi-dimensional arrays
--
data MArray sh s e where
  MArray  :: EltR sh                        -- ^ offset, used to implement slice (via basicUnsafeSlice)
          -> EltR sh                        -- ^ extent of dimensions == shape
          -> MutableBuffers (EltR e)        -- ^ mutable array payload
          -> MArray sh s e

type MVector = MArray DIM1

instance Elt e => V.MVector MVector e where
  {-# INLINE basicLength      #-}
  {-# INLINE basicUnsafeSlice #-}
  {-# INLINE basicOverlaps    #-}
  {-# INLINE basicUnsafeNew   #-}
  {-# INLINE basicInitialize  #-}
  {-# INLINE basicUnsafeRead  #-}
  {-# INLINE basicUnsafeWrite #-}
  {-# INLINE basicUnsafeClear #-}
  {-# INLINE basicSet         #-}
  {-# INLINE basicUnsafeCopy  #-}
  basicLength (MArray _ ((), n) _) = n

  basicUnsafeSlice j m (MArray ((), offset) _ buffers) =
    MArray ((), offset + j) ((),m) buffers

  basicOverlaps (MArray ((), i) ((),m) buffers1) (MArray ((), j) ((),n) buffers2) =
    (between i (j, j + n) || between j (i, i + m))
    && go (eltR @e) buffers1 buffers2
    where
      go :: forall a. TypeR a -> MutableBuffers a -> MutableBuffers a -> Bool
      go TupRunit           ()       ()       = False
      go (TupRpair aR1 aR2) (a1, a2) (b1, b2) = go aR1 a1 b1 || go aR2 a2 b2
      go (TupRsingle aR)    a        b
        | Refl <- reprIsSingle @ScalarType @a @MutableBuffer aR
        , MutableBuffer a' <- a
        , MutableBuffer b' <- b
        = a' == b'

      between :: Int -> (Int, Int) -> Bool
      between x (y, z) = x >= y && x < z

  basicUnsafeNew n = unsafePrimToPrim $ MArray ((), 0) ((),n) <$> newBuffers (eltR @e) n

  basicInitialize (MArray ((), i) ((),n) buffers) = unsafePrimToPrim $ void $ traverseDistribute f (eltR @e) buffers
    where
      f :: ScalarType t -> MutableBuffer t -> IO (MutableBuffer t)
      f tp b@(MutableBuffer fptr) = withForeignPtr fptr $ \ptr ->
        let
          sz = scalarTypeSize tp
          ptr' :: Ptr Word8
          ptr' = plusPtr (castPtr ptr) (i * sz)
        in
          b <$ fillBytes ptr' 0 (n * sz)

  basicUnsafeRead  (MArray ((), offset) _ mad) i   = unsafePrimToPrim $ toElt <$> readBuffers (eltR @e) mad (offset + i)
  basicUnsafeWrite (MArray ((), offset) _ mad) i v = unsafePrimToPrim $ writeBuffers (eltR @e) mad (offset + i) (fromElt v)

  -- Noop, since arrays do not contain references to external objects
  basicClear _ = return ()

  basicSet (MArray ((), i) ((), n) buffers) value = unsafePrimToPrim $ go (eltR @e) buffers (fromElt value)
    where
      go :: forall a. TypeR a -> MutableBuffers a -> a -> IO ()
      go TupRunit () () = return ()
      go (TupRpair t1 t2) (b1, b2) (v1, v2) = go t1 b1 v1 >> go t2 b2 v2
      go (TupRsingle t) b v
        | Refl <- reprIsSingle @ScalarType @a @MutableBuffer t
        , MutableBuffer fptr <- b
        , ScalarArrayDict <- scalarArrayDict t
        = withForeignPtr fptr $ \ptr -> writes (plusPtr ptr i) v n

      writes :: Storable a => Ptr a -> a -> Int -> IO ()
      writes _ _ 0 = return ()
      writes ptr v m = pokeElemOff ptr j v >> writes ptr v j
        where
          j = m - 1

  basicUnsafeCopy (MArray ((), dstOffset) _ dst) (MArray ((), srcOffset) ((), n) src) = unsafePrimToPrim $ go (eltR @e) dst src
    where
      go :: forall a. TypeR a -> MutableBuffers a -> MutableBuffers a -> IO ()
      go TupRunit         ()       ()       = return ()
      go (TupRpair t1 t2) (a1, a2) (b1, b2) = go t1 a1 b1 >> go t2 a2 b2
      go (TupRsingle t)   a        b
        | Refl <- reprIsSingle @ScalarType @a @MutableBuffer t
        , MutableBuffer afptr <- a
        , MutableBuffer bfptr <- b
        , ScalarArrayDict <- scalarArrayDict t
        = withForeignPtr afptr $ \aptr ->
          withForeignPtr bfptr $ \bptr ->
            copyBytes aptr bptr (n * sizeOf (undefined::a))
