{-# LANGUAGE GADTs               #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications    #-}
-- |
-- Module      : Data.Array.Accelerate.IO.Foreign.Ptr
-- Copyright   : [2017..2020] The Accelerate Team
-- License     : BSD3
--
-- Maintainer  : Trevor L. McDonell <trevor.mcdonell@gmail.com>
-- Stability   : experimental
-- Portability : non-portable (GHC extensions)
--

module Data.Array.Accelerate.IO.Foreign.Ptr
  where

import Data.Array.Accelerate.Array.Buffer
import Data.Array.Accelerate.Type
import Data.Array.Accelerate.Representation.Type
import Data.Array.Accelerate.Representation.Elt
import Data.Array.Accelerate.Sugar.Array
import Data.Array.Accelerate.Sugar.Elt
import Data.Array.Accelerate.Sugar.Shape
import qualified Data.Array.Accelerate.Representation.Array         as R

import Foreign.Ptr
import Foreign.ForeignPtr
import Foreign.ForeignPtr.Unsafe
import Foreign.Marshal.Utils
import System.IO.Unsafe

-- | A family of types which represent a collection of 'Ptr's. The
-- structure of the collection depends on the element type @e@.
--
type Ptrs e = Distribute Ptr e

-- | /O(n)/. Copies data from a set of 'Ptrs' as an Accelerate array. The type of
-- elements @e@ in the output Accelerate array determines the structure of the
-- collection.
--
-- Data is considered to be in row-major order. You must ensure that each of the
-- input pointers contains the right number of elements. You should also make sure
-- that the data is suitably aligned.
--
-- The data may not be modified through the 'Ptrs' afterwards.
--
-- **Note**: You are responsible for ensuring that the data remains alive for
-- the duration of the Accelerate computation, and for freeing it afterwards.
-- Be aware that @run@ combinators may already return results to Haskell lazily
-- once some computations have completed, while other Accelerate code is still
-- running and using arrays. In some cases, it is even possible that Accelerate
-- code is still running after /all/ results have been returned. Use the API in
-- "Data.Array.Accelerate.IO.Foreign.ForeignPtr" when in doubt.
--
-- In prior versions of accelerate-io, this function would reuse the existing memory
-- instead of allocating new memory for the Accelerate array. However, Accelerate
-- now places a header at the start of each allocation, and objects are allocated
-- outside of the GHC heap. This is incompatible with the old design of accelerate-io.
-- Hence this function is deprecated. Users should switch to copyPtrs or
-- use the copy-free functions from "Data.Array.Accelerate.IO.Foreign.ForeignPtr".
--
-- @since 1.1.0.0@
--
{-# INLINE fromPtrs #-}
{-# DEPRECATED fromPtrs "Switch to copyPtrs or functions from Data.Array.Accelerate.IO.Foreign.ForeignPtr" #-}
fromPtrs :: forall sh e. (Shape sh, Elt e) => sh -> Ptrs (EltR e) -> Array sh e
fromPtrs sh ps = unsafePerformIO $ copyPtrs sh ps

-- | /O(n)/. Copies data from a set of 'Ptrs' to an Accelerate array. The type of
-- elements @e@ in the output Accelerate array determines the structure of the
-- collection.
--
-- Data is considered to be in row-major order. You must ensure that each of the
-- input pointers contains the right number of elements. You should also make sure
-- that the data is suitably aligned and remains live during the call to this function.
--
-- @since 2.0.0.0@
--
copyPtrs :: forall sh e. (Shape sh, Elt e) => sh -> Ptrs (EltR e) -> IO (Array sh e)
copyPtrs sh ps = (Array. R.Array (fromElt sh)) <$> traverseDistribute copyPtr (eltR @e) ps
  where
    sz = size sh
    copyPtr :: ScalarType t -> Ptr t -> IO (Buffer t)
    copyPtr tp inPtr = do
      output@(MutableBuffer fptr) <- newBuffer tp sz
      -- Copy data
      withForeignPtr fptr $ \outPtr ->
        copyBytes outPtr inPtr (sz * scalarTypeSize tp)
      return $ unsafeFreezeBuffer output

-- | /O(1)/. Yield the underlying 'Ptrs' backing the given Accelerate array. The
-- element type @e@ will determine the structure of the output collection.
--
-- Data is considered to be in row-major order.
--
-- @since 1.1.0.0@
--
{-# INLINE toPtrs #-}
toPtrs :: forall sh e. (Shape sh, Elt e) => Array sh e -> Ptrs (EltR e)
toPtrs (Array (R.Array _ buffers)) =
  mapDistribute (\_ (Buffer ptr) -> unsafeForeignPtrToPtr ptr) (eltR @e) buffers
