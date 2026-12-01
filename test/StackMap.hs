{-# LANGUAGE LambdaCase #-}

module StackMap where

import Data.Foldable (for_)
import Effectful
import Hedgehog (evalEither, property, (===))
import Test.Syd
import Test.Syd.Hedgehog ()

import H2JVM.Analyse.StackMap
import H2JVM.Builder.Code
import H2JVM.ClassFile.AccessFlags (MethodAccessFlag (..))
import H2JVM.ClassFile.Method (StackMapFrame (..))
import H2JVM.Descriptor
import H2JVM.Instruction
import H2JVM.Internal.Convert
import H2JVM.Type

import H2JVM.Type qualified as JVM

spec :: Spec
spec = describe "StackMap Analysis Tests" $ do
    describe "Max Stack and Locals Calculation" $ do
        it "Calculates max stack and locals accurately for 1-slot types" $ do
            let (_, _, code) = runPureEff $ runCodeBuilder $ do
                    emit IConst1
                    emit IConst1
                    emit IAdd
                    emit $ IStore 1
                    emit Return

            property $ do
                let md = MethodDescriptor [] VoidReturn
                (_, maxStack, maxLocals) <- evalEither $ calculateStackMapFrames jloName [MStatic] md code

                maxStack === 2
                maxLocals === 2
        it "Accounts for Double & Long requiring 2 slots" $ do
            let (_, _, code) = runPureEff $ runCodeBuilder $ do
                    emit $ GetStatic (ClassInfoType "Math") "PI" (PrimitiveFieldType JVM.JDouble)
                    emit IConst1
                    emit Return

            property $ do
                let md = MethodDescriptor [PrimitiveFieldType JVM.JDouble, PrimitiveFieldType JVM.JInt] VoidReturn
                (_, maxStack, maxLocals) <- evalEither $ calculateStackMapFrames jloName [MStatic] md code

                maxStack === 3
                maxLocals === 3 -- 2 slots for double param, 1 slot for int param
        it "Counts long and double constants as 2 stack slots" $ do
            let (_, _, code) = runPureEff $ runCodeBuilder $ do
                    emit $ LDC (LDCLong 1)
                    emit $ LDC (LDCDouble 1)
                    emit Return

            property $ do
                let md = MethodDescriptor [] VoidReturn
                (_, maxStack, _) <- evalEither $ calculateStackMapFrames jloName [MStatic] md code

                maxStack === 4
        it "Detects peak stack size hidden in the middle of a basic block" $ do
            let (_, _, code) = runPureEff $ runCodeBuilder $ do
                    emit IConst1
                    emit IConst1
                    emit IConst1
                    emit IConst1
                    -- peak = 4
                    emit IAdd
                    emit IAdd
                    emit IAdd
                    -- stack = 1
                    emit Return

            property $ do
                let md = MethodDescriptor [] VoidReturn
                (_, maxStack, maxLocals) <- evalEither $ calculateStackMapFrames jloName [MStatic] md code

                -- peak stack is 4, even though we end with only 1 on the stack
                maxStack === 4
                maxLocals === 0

        it "Includes 'this' in max_locals for instance methods" $ do
            let (_, _, code) = runPureEff $ runCodeBuilder $ do
                    emit Return

            property $ do
                let md = MethodDescriptor [PrimitiveFieldType JInt] VoidReturn
                (_, maxStack, maxLocals) <- evalEither $ calculateStackMapFrames jloName [] md code

                maxStack === 0
                maxLocals === 2

        describe "Wide Type Memory Layout Checks" $ do
            it "Counts long and double locals as 2 slots" $ do
                let (_, _, code) = runPureEff $ runCodeBuilder $ do
                        emit $ LDC (LDCLong 1)
                        emit $ LStore 0
                        emit $ LDC (LDCDouble 1)
                        emit $ DStore 4
                        emit $ LLoad 0
                        emit $ DLoad 4
                        emit Return

                property $ do
                    let md = MethodDescriptor [] VoidReturn
                    (_, maxStack, maxLocals) <- evalEither $ calculateStackMapFrames jloName [MStatic] md code

                    maxStack === 4
                    maxLocals === 6

            it "Types the results of long arithmetic, shifts and comparisons" $ do
                let one = LDC (LDCLong 1)
                    long = [LocalVariable (PrimitiveFieldType JVM.JLong), Uninitialised]
                    int = [LocalVariable (PrimitiveFieldType JVM.JInt)]
                    resultOf insts =
                        analyseBlockDiff (Frame [] []) (BasicBlock 0 (insts <> [LStore 0]) Nothing Nothing)

                property $ do
                    for_ [LAdd, LSub, LMul, LDiv, LRem, LAnd, LOr, LXor] $ \op -> do
                        result <- evalEither $ resultOf [one, one, op]
                        result === Frame long []
                    for_ [LShl, LShr, LUShr] $ \op -> do
                        result <- evalEither $ resultOf [one, IConst1, op]
                        result === Frame long []
                    negated <- evalEither $ resultOf [one, LNeg]
                    negated === Frame long []
                    compared <- evalEither $ resultOf [one, one, LCmp]
                    compared.locals === int
                    compared.stack === []

            it "stores into the second slot of a wide local invalidate it" $ do
                let block = BasicBlock 0 [IConst0, IStore 1] Nothing Nothing

                property $ do
                    let top = Frame{locals = [LocalVariable (PrimitiveFieldType JVM.JLong), Uninitialised], stack = []}

                    resultingFrame <- evalEither $ analyseBlockDiff top block

                    resultingFrame.locals === [Uninitialised, LocalVariable (PrimitiveFieldType JInt)]

            it "Counts a chopped wide local once" $ do
                let (l, _, _) = runPureEff $ runCodeBuilder newLabel
                let int = LocalVariable (PrimitiveFieldType JInt)
                    long = LocalVariable (PrimitiveFieldType JVM.JLong)

                property $
                    diffFrames (Frame [int, long, Uninitialised] []) (Frame [int] []) l === ChopFrame 1 l

            it "Does not fall through ireturn, lreturn or dreturn" $
                for_ [IReturn, LReturn, DReturn] $ \ret -> do
                    let (l, _, code) = runPureEff $ runCodeBuilder $ do
                            l <- newLabel
                            emit IConst0
                            emit $ If (IfEq l)
                            emit IConst0
                            emit $ IStore 0
                            emit IConst0
                            emit ret
                            emit $ Label l
                            emit Return
                            pure l
                    let md = MethodDescriptor [] VoidReturn

                    fmap (\(frames, _, _) -> frames) (calculateStackMapFrames jloName [MStatic] md code)
                        `shouldSatisfy` \case
                            Right frames -> frames == [SameFrame l]
                            Left _ -> False

            it "topFrame explicitly pads Wide method arguments with Uninitialised slots" $ do
                property $ do
                    let md = MethodDescriptor [PrimitiveFieldType JDouble, PrimitiveFieldType JInt] VoidReturn

                    let startFrame = topFrame jloName [MStatic] md

                    startFrame.locals
                        === [ LocalVariable (PrimitiveFieldType JDouble)
                            , Uninitialised
                            , LocalVariable (PrimitiveFieldType JInt)
                            ]

            it "stores correctly invalidates the subsequent index when saving a wide type" $ do
                let block =
                        BasicBlock
                            0
                            [ GetStatic (ClassInfoType "Math") "PI" (PrimitiveFieldType JDouble)
                            , IStore 1 -- store the double into index 1, which should invalidate index 2
                            ]
                            Nothing
                            Nothing

                property $ do
                    let initialLocals = replicate 4 (LocalVariable (PrimitiveFieldType JInt))
                    let top = Frame{locals = initialLocals, stack = []}

                    resultingFrame <- evalEither $ analyseBlockDiff top block

                    resultingFrame.locals
                        === [ LocalVariable (PrimitiveFieldType JInt) -- unchanged
                            , LocalVariable (PrimitiveFieldType JDouble) -- the double we stored
                            , Uninitialised -- the slot after the double must be invalidated
                            , LocalVariable (PrimitiveFieldType JInt) -- unchanged
                            ]
