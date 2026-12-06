{-# LANGUAGE AllowAmbiguousTypes  #-}
{-# LANGUAGE GADTs                #-}
{-# LANGUAGE ScopedTypeVariables  #-}
{-# LANGUAGE TypeApplications     #-}
-- |
-- Module      : Data.Array.Accelerate.IO.Foreign.ForeignPtr
-- Copyright   : [2017..2020] The Accelerate Team
-- License     : BSD3
--
-- Maintainer  : Trevor L. McDonell <trevor.mcdonell@gmail.com>
-- Stability   : experimental
-- Portability : non-portable (GHC extensions)
--

module Data.Array.Accelerate.IO.Foreign.ForeignPtr
  where

import Data.Array.Accelerate.Array.Buffer
import Data.Array.Accelerate.Type
import Data.Array.Accelerate.Representation.Type
import Data.Array.Accelerate.Representation.Elt
import Data.Array.Accelerate.Sugar.Array
import Data.Array.Accelerate.Sugar.Elt
import Data.Array.Accelerate.Sugar.Shape
import qualified Data.Array.Accelerate.Representation.Array         as R

import Foreign.ForeignPtr
import Foreign.Marshal.Utils
import System.IO.Unsafe
import Data.Typeable

-- | A family of types which represent a collection of 'ForeignPtr's. The
-- structure of the collection depends on the element type @e@.
--
type ForeignPtrs e = Distribute ForeignPtr e

-- | /O(n)/. Copies data from a set of 'ForeignPtrs' to an Accelerate array. The type of
-- elements @e@ in the output Accelerate array determines the structure of the
-- collection.
--
-- Data is considered to be in row-major order. You must ensure that each of the
-- input pointers contains the right number of elements. You should also make sure
-- that the data is suitably aligned.
--
-- The data may not be modified through the 'ForeignPtr's afterwards.
--
-- In prior versions of accelerate-io, this function would reuse the existing memory
-- instead of allocating new memory for the Accelerate array. However, Accelerate
-- now places a header at the start of each allocation, and objects are allocated
-- outside of the GHC heap. This is incompatible with the old design of accelerate-io.
-- Hence this function is deprecated. Users should switch to copyForeignPtrs or
-- unsafeFromForeignPtrs.
--
-- @since 1.1.0.0@
--
{-# INLINE fromForeignPtrs #-}
{-# DEPRECATED fromForeignPtrs "Switch to copyForeignPtrs (or unsafeFromForeignPtrs after reading all caveats of this function)" #-}
fromForeignPtrs :: forall sh e. (Shape sh, Elt e) => sh -> ForeignPtrs (EltR e) -> Array sh e
fromForeignPtrs sh fps = unsafePerformIO $ copyForeignPtrs sh fps

-- | /O(n)/. Copies data from a set of 'ForeignPtrs' to an Accelerate array. The type of
-- elements @e@ in the output Accelerate array determines the structure of the
-- collection.
--
-- Data is considered to be in row-major order. You must ensure that each of the
-- input pointers contains the right number of elements. You should also make sure
-- that the data is suitably aligned.
--
-- @since 2.0.0.0@
--
copyForeignPtrs :: forall sh e. (Shape sh, Elt e) => sh -> ForeignPtrs (EltR e) -> IO (Array sh e)
copyForeignPtrs sh fps = (Array . R.Array (fromElt sh)) <$> traverseDistribute copyForeignPtr (eltR @e) fps
  where
    sz = size sh
    copyForeignPtr :: ScalarType t -> ForeignPtr t -> IO (Buffer t)
    copyForeignPtr tp input = do
      output@(MutableBuffer fptr) <- newBuffer tp sz
      -- Copy data
      withForeignPtr input $ \inPtr ->
        withForeignPtr fptr $ \outPtr ->
          copyBytes outPtr inPtr (sz * scalarTypeSize tp)
      return $ unsafeFreezeBuffer output

-- | /O(1)/. Treat the set of 'ForeignPtrs' as an Accelerate array. The type of
-- elements @e@ in the output Accelerate array determines the structure of the
-- collection.
--
-- This function is unsafe; it makes the following assumptions on the input:
-- 1. The input originates from 'mallocForeignPtr' or 'toForeignPtrs'.
-- 2. The memory of the input pointers contains the right number of elements ('size sh').
-- 3. The data will not be modified through the 'ForeignPtr's after a call to this function.
--
-- Use 'copyForeignPtrs' if the 'ForeignPtrs' do not originate from 'mallocForeignPtr' or 'toForeignPtrs'.
--
-- Data is considered to be in row-major order.
--
-- @since 2.0.0.0@
--
unsafeFromForeignPtrs :: forall sh e. (Shape sh, Elt e) => sh -> ForeignPtrs (EltR e) -> Array sh e
unsafeFromForeignPtrs sh ptrs = Array $ R.Array
  (fromElt sh)
  (mapDistribute (\_ ptr -> Buffer ptr) (eltR @e) ptrs)

-- | Allocates memory, that may later be used for Accelerate arrays.
--
-- The typical usage pattern of this function is:
-- 1. Allocate memory using 'mallocForeignPtr'.
-- 2. Write to the memory.
-- 3. Convert the ForeignPtrs to an Array using 'unsafeFromForeignPtrs'.
-- 4. Use this array in an Accelerate program.
--
-- Note that this function requires an explicit type application, eg use
-- 'mallocForeignPtr @Bool 67' to allocate an array of size 67 containing booleans.
--
-- The size is given in number of elements. Accelerate stores multi-dimensional data
-- in row-major order, and the size of a multi-dimensional is the product of the sizes
-- per dimension.
--
-- @since 2.0.0.0@
--
mallocForeignPtr :: forall e. (Elt e) => Int -> IO (ForeignPtrs (EltR e))
mallocForeignPtr sz = go (eltR @e)
  where
    go :: forall t. TypeR t -> IO (ForeignPtrs t)
    go TupRunit = return ()
    go (TupRpair t1 t2) = (,) <$> go t1 <*> go t2
    go (TupRsingle t)
      | Refl <- reprIsSingle @ScalarType @t @ForeignPtr t = do
        MutableBuffer ptr <- newBuffer t sz
        return ptr

-- | /O(1)/. Yield the 'ForeignPtr's underlying the given Accelerate 'Array'.
-- The element type @e@ will determine the structure of the output collection.
--
-- Data is considered to be in row-major order.
--
-- @since 1.1.0.0@
--
{-# INLINE toForeignPtrs #-}
toForeignPtrs :: forall sh e. (Shape sh, Elt e) => Array sh e -> ForeignPtrs (EltR e)
toForeignPtrs (Array (R.Array _ buffers)) = mapDistribute (\_ (Buffer ptr) -> ptr) (eltR @e) buffers

