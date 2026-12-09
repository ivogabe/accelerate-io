{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE TypeApplications      #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE TypeSynonymInstances  #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}
-- |
-- Module      : Data.Array.Accelerate.IO.Data.Vector.Generic
-- Copyright   : [2017..2020] The Accelerate Team
-- License     : BSD3
--
-- Maintainer  : Trevor L. McDonell <trevor.mcdonell@gmail.com>
-- Stability   : experimental
-- Portability : non-portable (GHC extensions)
--
-- This module provides an instance for 'Data.Vector.Generic.Vector', for
-- immutable vectors from the @vector@ package backed by Accelerate arrays.
--
-- This allows computations written with the @vector@ library to read from and
-- store into, arrays which can then be passed directly to an Accelerate
-- computation.
--
-- @since 0.1.0.0
--

module Data.Array.Accelerate.IO.Data.Vector.Generic
  ( {- instance V.Vector Vector e -} )
  where

import Data.Array.Accelerate.Array.Buffer                           as A
import Data.Array.Accelerate.IO.Data.Vector.Generic.Mutable         as A
import Data.Array.Accelerate.Sugar.Array                            as A
import Data.Array.Accelerate.Sugar.Elt                              as A
import qualified Data.Array.Accelerate.Representation.Array         as R
import Data.Array.Accelerate.Representation.Elt
import Data.Array.Accelerate.Representation.Type
import Data.Array.Accelerate.Type

import qualified Data.Vector.Generic                                as V
import qualified Data.Vector.Generic.Mutable                        as M

import Control.Monad.Primitive
import Data.Typeable
import Foreign.Marshal.Utils
import Foreign.ForeignPtr
import Foreign.Ptr
import System.IO.Unsafe

type instance V.Mutable Vector = MVector

instance Elt e => V.Vector Vector e where
  {-# INLINE basicUnsafeFreeze #-}
  {-# INLINE basicUnsafeThaw   #-}
  {-# INLINE basicLength       #-}
  {-# INLINE basicUnsafeSlice  #-}
  {-# INLINE basicUnsafeIndexM #-}
  {-# INLINE basicUnsafeCopy   #-}
  basicUnsafeFreeze array@(MArray ((), offset) ((), n) buffers) =
    unsafePrimToPrim $ do
      s <- isSlice array
      buffers' <-
        if s then do
          let
            f :: ScalarType t -> MutableBuffer t -> IO (Buffer t)
            f tp (MutableBuffer fptr) = do
              let sz = scalarTypeSize tp
              MutableBuffer newFptr <- newBuffer tp n
              withForeignPtr fptr $ \ptr ->
                withForeignPtr newFptr $ \newPtr ->
                  copyBytes newPtr (plusPtr ptr (offset * sz)) (n * sz)
              return $ Buffer newFptr
          traverseDistribute f (eltR @e) buffers
        else
          return $ mapDistribute
            (\_ (MutableBuffer fptr) -> Buffer fptr) (eltR @e) buffers
      return $ Array $ R.Array ((), n) buffers'

  basicUnsafeThaw = return . thaw

  basicLength (Array (R.Array ((),n) _)) = n

  basicUnsafeSlice 0 m array@(Array (R.Array ((), n) _))
    | m == n = array
  basicUnsafeSlice i m (Array (R.Array _ buffers)) = unsafePerformIO $ do
    -- We cannot reuse the existing memory for a slice. Accelerate places a
    -- header just before each buffer, and by using internal pointers in an
    -- existing allocation of a buffer, the header would not be in the place
    -- expected by Accelerate. To still support the interface provided by
    -- Data.Vector.Generic, we must implement slice in a less efficient way
    -- (which is probably better than not supporting this interface at all).
    let
      f :: ScalarType t -> Buffer t -> IO (Buffer t)
      f tp (Buffer fptr) = do
        let sz = scalarTypeSize tp
        MutableBuffer newFptr <- newBuffer tp m
        withForeignPtr fptr $ \ptr ->
          withForeignPtr newFptr $ \newPtr ->
            copyBytes newPtr (plusPtr ptr (i * sz)) (m * sz)
        return $ Buffer newFptr
    buffers' <- traverseDistribute f (eltR @e) buffers

    return $ Array $ R.Array ((), m) buffers'    

  basicUnsafeIndexM array i = return $ array A.!! i

  basicUnsafeCopy dst src =
    M.basicUnsafeCopy dst $ thaw src

-- | Checks whether a mutable array is a slice into a larger mutable array.
isSlice :: forall e s. Elt e => MVector s e -> IO Bool
isSlice (MArray ((), 0) ((), n) buffers) = go (eltR @e) buffers
  where
    go :: forall t. TypeR t -> MutableBuffers t -> IO Bool
    go TupRunit _ = return False
    go (TupRpair t1 t2) (b1, b2) = (||) <$> go t1 b1 <*> go t2 b2
    go (TupRsingle tp) b
      | Refl <- reprIsSingle @ScalarType @t @MutableBuffer tp
      , MutableBuffer fptr <- b = do
        byteSize <- withForeignPtr fptr $ \ptr -> memoryByteSize (castPtr ptr)
        return $ fromIntegral byteSize /= n * scalarTypeSize tp
isSlice _ = return False

thaw :: forall e s. Elt e => Vector e -> MVector s e
thaw (Array (R.Array sh buffers)) =
  MArray ((), 0) sh $
    mapDistribute (\_ (Buffer fptr) -> MutableBuffer fptr) (eltR @e) buffers
