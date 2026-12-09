{-# LANGUAGE BangPatterns        #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE TypeFamilies        #-}
{-# LANGUAGE TypeOperators       #-}
-- |
-- Module      : Data.Array.Accelerate.IO.Data.Vector.Storable
-- Copyright   : [2012..2020] The Accelerate Team
-- License     : BSD3
--
-- Maintainer  : Trevor L. McDonell <trevor.mcdonell@gmail.com>
-- Stability   : experimental
-- Portability : non-portable (GHC extensions)
--
-- Efficient non-copying conversion between 'Data.Vector.Storable' vectors and
-- Accelerate 'Array's.
--

module Data.Array.Accelerate.IO.Data.Vector.Storable (

  Vectors,
  toVectors,
  fromVectors,

) where

import Data.Array.Accelerate.Array.Buffer
import Data.Array.Accelerate.Error
import Data.Array.Accelerate.Representation.Elt
import Data.Array.Accelerate.Representation.Type
import Data.Array.Accelerate.Sugar.Array                            hiding ( Vector )
import Data.Array.Accelerate.Sugar.Elt
import Data.Array.Accelerate.Sugar.Shape
import Data.Array.Accelerate.Type
import qualified Data.Array.Accelerate.Representation.Array         as R
import qualified Data.Array.Accelerate.Representation.Shape         as R

import Data.Vector.Storable
import Foreign.ForeignPtr
import Foreign.Marshal.Utils
import System.IO.Unsafe


-- | A family of types that represents a collection of storable 'Vector's. The
-- structure of the collection depends on the element type @e@.
--
-- For example:
--
--   * if @e :: Int@,             then @Vectors (EltR e) :: Vector Int@
--
--   * if @e :: (Double, Float)@, then @Vectors (EltR e) :: (((), Vector Double), Vector Float)@
--
type Vectors e = Distribute Vector e


-- | /O(n)/. Copies a set of storable vectors into Accelerate arrays. The type of
-- elements @e@ in the output Accelerate array determines the structure  of the
-- collection that will be required as the second argument. See 'Vectors'.
--
-- Data will be consumed from the vector in row-major order. You must make sure
-- that each of the input vectors contains the right number of elements
--
{-# INLINE fromVectors #-}
fromVectors :: forall sh e. (HasCallStack, Shape sh, Elt e) => sh -> Vectors (EltR e) -> Array sh e
fromVectors sh vecs = Array $ R.Array (fromElt sh) $ mapDistribute f (eltR @e) vecs
  where
    n = size sh

    f :: ScalarType t -> Vector t -> Buffer t
    f tp vec = boundsCheck "shape mismatch" (vsize == n) $ unsafePerformIO $ do
      -- We cannot reuse the memory from the Vector, since Accelerate places
      -- header before each allocation (and always expects that header to be
      -- there).
      MutableBuffer newFptr <- newBuffer tp n
      withForeignPtr vecFptr $ \vecPtr ->
        withForeignPtr newFptr $ \newPtr ->
          copyBytes newPtr vecPtr (n * scalarTypeSize tp)
      return $ Buffer newFptr
      where
        (vecFptr, vsize) = unsafeToForeignPtr0 vec


-- | /O(1)/. Turn the Accelerate array into a collection of storable 'Vector's.
-- The element type of the array @e@ will determine the structure of the output
-- collection. See 'Vectors'.
--
-- Data will be output in row-major order.
--
{-# INLINE toVectors #-}
toVectors :: forall sh e. (Shape sh, Elt e) => Array sh e -> Vectors (EltR e)
toVectors (Array (R.Array sh buffers)) = mapDistribute f (eltR @e) buffers
  where
    sz = R.size (shapeR @sh) sh
    f :: ScalarType t -> Buffer t -> Vector t
    f _ (Buffer fptr) = unsafeFromForeignPtr0 fptr sz
