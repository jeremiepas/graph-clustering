{-# LANGUAGE StrictData #-}
-- | Private seeded generator used by the search. This module is not exposed.
module Graph.Clustering.Internal
  ( Gen
  , mkGen
  , uniformInt
  , uniformDouble
  ) where

import Data.Bits (shiftR, xor)
import Data.Word (Word64)

-- | State of the small seeded generator used by the search.
newtype Gen = Gen Word64
  deriving (Eq, Show)

-- | A generator from a 64-bit seed.
mkGen :: Word64 -> Gen
mkGen = Gen

golden :: Word64
golden = 0x9e3779b97f4a7c15

mix64 :: Word64 -> Word64
mix64 z0 =
  let z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
  in z2 `xor` (z2 `shiftR` 31)

nextWord64 :: Gen -> (Word64, Gen)
nextWord64 (Gen s) =
  let s' = s + golden
  in (mix64 s', Gen s')

-- | Uniform integer in @[0, n)@; @0@ when @n <= 0@.
uniformInt :: Int -> Gen -> (Int, Gen)
uniformInt n g
  | n <= 0 = (0, g)
  | otherwise =
      let (w, g') = nextWord64 g
      in (fromIntegral (w `mod` fromIntegral n), g')

-- | Uniform 'Double' in @[0, 1)@ from the top 53 bits.
uniformDouble :: Gen -> (Double, Gen)
uniformDouble g =
  let (w, g') = nextWord64 g
  in (fromIntegral (w `shiftR` 11) * (1 / 9007199254740992), g')
