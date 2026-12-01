-- | Numeric conversions from high level representations to the JVM representations.
module H2JVM.Internal.Convert.Numbers (toJVMFloat, toJVMLong, toJVMDouble) where

import Data.Binary.Get (getWord32be, runGet)
import Data.Binary.Put (putDoublebe, putFloatbe, runPut)
import Data.Bits (Bits (..))
import Data.Int (Int64)

import H2JVM.Internal.Raw.Types (U4)

-- | Converts a Haskell float to the JVM representation.
toJVMFloat :: Float -> U4
toJVMFloat f = runGet getWord32be (runPut $ putFloatbe f) -- This is probably very inefficient

{- | Converts a Haskell long to the JVM representation (two 'U4's), splitting the long into its high and low bits.
>>> toJVMLong 1234
(0,1234)
>>> toJVMLong 4294967296
(1,0)
-}
toJVMLong :: Int64 -> (U4, U4)
toJVMLong l = (fromIntegral (l `shiftR` 32), fromIntegral l) -- intentionally truncate

-- | Converts a Haskell Double to the JVM representation (two 'U4's), splitting the value into its high and low bits.
toJVMDouble :: Double -> (U4, U4)
toJVMDouble d = do
    let bs = runPut (putDoublebe d)
    flip runGet bs $ do
        high <- getWord32be
        low <- getWord32be
        pure (high, low)
