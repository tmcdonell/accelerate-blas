{-# LANGUAGE ConstraintKinds     #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators       #-}
{-# LANGUAGE ViewPatterns        #-}
-- |
-- Module      : Test.BLAS
-- Copyright   : [2017..2020] Trevor L. McDonell
-- License     : BSD3
--
-- Maintainer  : Trevor L. McDonell <trevor.mcdonell@gmail.com>
-- Stability   : experimental
-- Portability : non-portable (GHC extensions)
--

module Test.BLAS ( testBLAS )
  where

import Test.Util
import Test.BLAS.Level2
import Test.BLAS.Level3

import Data.Array.Accelerate (Z(..), (:.)(..), fromList, indexArray, use)
import qualified Data.Array.Accelerate.Numeric.Sum as Sum

import Hedgehog (property, withTests, (===))
import Test.Tasty
import Test.Tasty.Hedgehog (testProperty)


testBLAS :: Run -> TestTree
testBLAS run =
  testGroup "BLAS"
    [ test_level2 run
    , test_level3 run
    , testGroup "Compensated summation"
      [ test_kbn run "Float"  (1e20 :: Float)
      , test_kbn run "Double" (1e100 :: Double)
      ]
    ]

test_kbn :: (Sum.Summation Sum.KBN a, Num a, Eq a, Show a) => Run -> String -> a -> TestTree
test_kbn run name large =
  testProperty name $ withTests 1 $ property $ do
    let input = fromList (Z :. 4) [1, large, 1, negate large]
        result = run (Sum.sum Sum.kbn (use input))
    indexArray result Z === 2
