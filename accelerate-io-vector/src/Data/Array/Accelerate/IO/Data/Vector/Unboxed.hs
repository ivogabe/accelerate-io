{-# LANGUAGE BangPatterns        #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications    #-}
-- |
-- Module      : Data.Array.Accelerate.IO.Data.Vector.Unboxed
-- Copyright   : [2017..2020] The Accelerate Team
-- License     : BSD3
--
-- Maintainer  : Trevor L. McDonell <trevor.mcdonell@gmail.com>
-- Stability   : experimental
-- Portability : non-portable (GHC extensions)
--
-- Efficient conversion between 'Data.Vector.Unboxed' vectors and Accelerate
-- 'Array's.
--

module Data.Array.Accelerate.IO.Data.Vector.Unboxed (

  Unbox(..),
  toUnboxed,
  fromUnboxed,

) where

import Data.Vector.Unboxed.Base                                     hiding ( Unbox )
import qualified Data.Vector.Unboxed                                as U

import Data.Array.Accelerate.IO.Data.Vector.Primitive.Internal

import Data.Array.Accelerate.Array.Buffer
import Data.Array.Accelerate.Sugar.Array                            as A hiding ( Vector )
import Data.Array.Accelerate.Sugar.Shape
import Data.Array.Accelerate.Sugar.Elt
import Data.Array.Accelerate.Type
import qualified Data.Array.Accelerate.Representation.Array         as R
import qualified Data.Array.Accelerate.Representation.Shape         as R


-- | /O(n)/. Convert an Unboxed vector into an Accelerate array.
--
-- If the underlying vectors are always copied.
--
-- @since 0.1.0.0@
--
{-# INLINE fromUnboxed #-}
fromUnboxed :: Unbox e => Vector e -> Array DIM1 e
fromUnboxed v = Array (R.Array ((), U.length v) (buffersOfUnboxed v))


-- | /O(n)/. Convert an Accelerate array into an Unboxed vector.
--
-- @since 0.1.0.0@
--
{-# INLINE toUnboxed #-}
toUnboxed :: forall sh e. (Shape sh, Unbox e) => Array sh e -> Vector e
toUnboxed (Array (R.Array sh adata)) = unboxedOfBuffers (R.size (shapeR @sh) sh) adata


-- Instances
-- ---------

class (U.Unbox e, Elt e) => Unbox e where
  buffersOfUnboxed :: U.Vector e -> Buffers (EltR e)
  unboxedOfBuffers :: Int -> Buffers (EltR e) -> U.Vector e

instance Unbox () where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed V_Unit{} = ()
  unboxedOfBuffers !n () = V_Unit n

instance Unbox Int where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Int v) = bufferOfVector scalarType v
  unboxedOfBuffers !n v = V_Int (vectorOfBuffer scalarType n v)

instance Unbox Int8 where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Int8 v) = bufferOfVector scalarType v
  unboxedOfBuffers !n v = V_Int8 (vectorOfBuffer scalarType n v)

instance Unbox Int16 where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Int16 v) = bufferOfVector scalarType v
  unboxedOfBuffers !n v = V_Int16 (vectorOfBuffer scalarType n v)

instance Unbox Int32 where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Int32 v) = bufferOfVector scalarType v
  unboxedOfBuffers !n v = V_Int32 (vectorOfBuffer scalarType n v)

instance Unbox Int64 where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Int64 v)  = bufferOfVector scalarType v
  unboxedOfBuffers !n v = V_Int64 (vectorOfBuffer scalarType n v)

instance Unbox Word where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Word v) = bufferOfVector scalarType v
  unboxedOfBuffers !n v = V_Word (vectorOfBuffer scalarType n v)

instance Unbox Word8 where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Word8 v) = bufferOfVector scalarType v
  unboxedOfBuffers !n v = V_Word8 (vectorOfBuffer scalarType n v)

instance Unbox Word16 where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Word16 v) = bufferOfVector scalarType v
  unboxedOfBuffers !n v = V_Word16 (vectorOfBuffer scalarType n v)

instance Unbox Word32 where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Word32 v) = bufferOfVector scalarType v
  unboxedOfBuffers !n v = V_Word32 (vectorOfBuffer scalarType n v)

instance Unbox Word64 where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Word64 v) = bufferOfVector scalarType v
  unboxedOfBuffers !n v = V_Word64 (vectorOfBuffer scalarType n v)

instance Unbox Float where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Float v) = bufferOfVector scalarType v
  unboxedOfBuffers !n v = V_Float (vectorOfBuffer scalarType n v)

instance Unbox Double where
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Double v) = bufferOfVector scalarType v
  unboxedOfBuffers !n v = V_Double (vectorOfBuffer scalarType n v)

instance (Unbox a, Unbox b) => Unbox (a, b) where
  {-# INLINE buffersOfUnboxed #-}
  buffersOfUnboxed (V_2 _ a b) =
    (((), buffersOfUnboxed a), buffersOfUnboxed b)
  --
  {-# INLINE unboxedOfBuffers #-}
  unboxedOfBuffers !n (((), a), b) =
    V_2 n (unboxedOfBuffers n a)
          (unboxedOfBuffers n b)

instance (Unbox a, Unbox b, Unbox c) => Unbox (a, b, c) where
  {-# INLINE buffersOfUnboxed #-}
  buffersOfUnboxed (V_3 _ a b c) =
    ((((), buffersOfUnboxed a), buffersOfUnboxed b), buffersOfUnboxed c)
  --
  {-# INLINE unboxedOfBuffers #-}
  unboxedOfBuffers !n ((((), a), b), c) =
    V_3 n (unboxedOfBuffers n a)
          (unboxedOfBuffers n b)
          (unboxedOfBuffers n c)

instance (Unbox a, Unbox b, Unbox c, Unbox d) => Unbox (a, b, c, d) where
  {-# INLINE buffersOfUnboxed #-}
  buffersOfUnboxed (V_4 _ a b c d) =
    (((((), buffersOfUnboxed a)
          , buffersOfUnboxed b)
          , buffersOfUnboxed c)
          , buffersOfUnboxed d)
  --
  {-# INLINE unboxedOfBuffers #-}
  unboxedOfBuffers !n (((((), a), b), c), d) =
    V_4 n (unboxedOfBuffers n a)
          (unboxedOfBuffers n b)
          (unboxedOfBuffers n c)
          (unboxedOfBuffers n d)

instance (Unbox a, Unbox b, Unbox c, Unbox d, Unbox e) => Unbox (a, b, c, d, e) where
  {-# INLINE buffersOfUnboxed #-}
  buffersOfUnboxed (V_5 _ a b c d e) =
    ((((((), buffersOfUnboxed a)
           , buffersOfUnboxed b)
           , buffersOfUnboxed c)
           , buffersOfUnboxed d)
           , buffersOfUnboxed e)
  --
  {-# INLINE unboxedOfBuffers #-}
  unboxedOfBuffers !n ((((((), a), b), c), d), e) =
    V_5 n (unboxedOfBuffers n a)
          (unboxedOfBuffers n b)
          (unboxedOfBuffers n c)
          (unboxedOfBuffers n d)
          (unboxedOfBuffers n e)

instance (Unbox a, Unbox b, Unbox c, Unbox d, Unbox e, Unbox f) => Unbox (a, b, c, d, e, f) where
  {-# INLINE buffersOfUnboxed #-}
  buffersOfUnboxed (V_6 _ a b c d e f) =
    (((((((), buffersOfUnboxed a)
            , buffersOfUnboxed b)
            , buffersOfUnboxed c)
            , buffersOfUnboxed d)
            , buffersOfUnboxed e)
            , buffersOfUnboxed f)
  --
  {-# INLINE unboxedOfBuffers #-}
  unboxedOfBuffers !n (((((((), a), b), c), d), e), f) =
    V_6 n (unboxedOfBuffers n a)
          (unboxedOfBuffers n b)
          (unboxedOfBuffers n c)
          (unboxedOfBuffers n d)
          (unboxedOfBuffers n e)
          (unboxedOfBuffers n f)

{--
#if MIN_VERSION_vector(0,12,0)
instance Unbox a => Unbox (Complex a) where
#else
instance (RealFloat a, Unbox a) => Unbox (Complex a) where
#endif
  {-# INLINE buffersOfUnboxed #-}
  {-# INLINE unboxedOfBuffers #-}
  buffersOfUnboxed (V_Complex v2) = buffersOfUnboxed v2
  unboxedOfBuffers !n v2 = V_Complex (unboxedOfBuffers n v2)
--}

