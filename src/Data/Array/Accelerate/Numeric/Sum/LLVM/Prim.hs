{-# LANGUAGE GADTs        #-}
{-# LANGUAGE LambdaCase   #-}
{-# LANGUAGE ViewPatterns #-}
-- |
-- Module      : Data.Array.Accelerate.Numeric.Sum.LLVM.Prim
-- Copyright   : [2017..2020] Trevor L. McDonell
-- License     : BSD3
--
-- Maintainer  : Trevor L. McDonell <trevor.mcdonell@gmail.com>
-- Stability   : experimental
-- Portability : non-portable (GHC extensions)
--

module Data.Array.Accelerate.Numeric.Sum.LLVM.Prim (

  fadd, fsub, fmul,

) where

import Data.Array.Accelerate.Type
import Data.Array.Accelerate.Sugar.Elt

import Data.Array.Accelerate.LLVM.CodeGen.IR                        ( Operands(..), IROP(..) )
import Data.Array.Accelerate.LLVM.CodeGen.Monad                     ( CodeGen, freshLocalName, instr_ )
import Data.Array.Accelerate.LLVM.CodeGen.Sugar                     ( IROpenFun1(..) )

import LLVM.AST.Type.Downcast                                       ( downcast )
import LLVM.AST.Type.Name                                          ( nameToPrettyI )
import LLVM.AST.Type.Operand                                       ( Operand(..) )
import LLVM.AST.Type.Representation                                ( TypeOf(..) )
import qualified Data.Array.Accelerate.LLVM.Internal.LLVMPretty     as LP

import Prelude                                                      hiding (uncurry)


uncurry :: (Operands a -> Operands b -> c) -> Operands (((), a), b) -> c
uncurry f (OP_Unit `OP_Pair` x `OP_Pair` y) = f x y

-- | As (+), but don't allow potentially unsafe floating-point optimisations.
--
fadd :: FloatingType a -> IROpenFun1 arch env aenv ((((), EltR a), EltR a) -> EltR a)
fadd = \case
  TypeHalf   -> IRFun1 $ uncurry (binop (LP.FAdd []) TypeHalf)    -- the pattern match yields a ~ EltR a
  TypeFloat  -> IRFun1 $ uncurry (binop (LP.FAdd []) TypeFloat)
  TypeDouble -> IRFun1 $ uncurry (binop (LP.FAdd []) TypeDouble)

-- | As (-), but don't allow potentially unsafe floating-point optimisations.
--
fsub :: FloatingType a -> IROpenFun1 arch env aenv ((((), EltR a), EltR a) -> EltR a)
fsub = \case
  TypeHalf   -> IRFun1 $ uncurry (binop (LP.FSub []) TypeHalf)
  TypeFloat  -> IRFun1 $ uncurry (binop (LP.FSub []) TypeFloat)
  TypeDouble -> IRFun1 $ uncurry (binop (LP.FSub []) TypeDouble)

-- | As (*), but don't allow potentially unsafe floating-point optimisations.
--
fmul :: FloatingType a -> IROpenFun1 arch env aenv ((((), EltR a), EltR a) -> EltR a)
fmul = \case
  TypeHalf   -> IRFun1 $ uncurry (binop (LP.FMul []) TypeHalf)
  TypeFloat  -> IRFun1 $ uncurry (binop (LP.FMul []) TypeFloat)
  TypeDouble -> IRFun1 $ uncurry (binop (LP.FMul []) TypeDouble)

binop :: LP.ArithOp
      -> FloatingType a
      -> Operands a
      -> Operands a
      -> CodeGen arch (Operands a)
binop operation t (op t -> x) (op t -> y) = do
  name <- freshLocalName
  instr_ $ LP.Result (nameToPrettyI name)
                     (LP.Arith operation (downcast x) (LP.typedValue (downcast y)))
                     [] []
  return $ ir t (LocalReference (typeOf x) name)
