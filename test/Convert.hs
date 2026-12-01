{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}

module Convert (spec) where

import Data.Bits (shiftR)
import Data.Foldable (toList)
import Data.Word (Word32, Word64)
import Effectful
import GHC.Float (castWord64ToDouble)
import Hedgehog (MonadTest, evalEither, forAll, property, (===))
import Test.Syd hiding (shouldContain)
import Test.Syd.Hedgehog ()

import Data.List.NonEmpty qualified as NE
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import H2JVM
import H2JVM.Analyse.StackMap
import H2JVM.Builder
import H2JVM.Internal.Convert (convert, jloName)
import H2JVM.Internal.Convert.ConstantPool (ConstantPoolState (ConstantPoolState))
import H2JVM.Internal.Raw.ConstantPool (ConstantPoolInfo (..))
import H2JVM.Internal.Raw.MagicNumbers (accessFlag_ENUM, accessFlag_INTERFACE)
import H2JVM.Type (ClassInfoType (ClassInfoType))
import Util

import H2JVM.Internal.IndexedMap qualified as IM
import H2JVM.Internal.Raw.ClassFile qualified as Raw
import H2JVM.Internal.Raw.ConstantPool qualified as Raw
import H2JVM.Internal.Raw.Instruction qualified as Raw

spec :: Spec
spec = describe "test conversions" $ do
    frameAnalysis
    it "Converts a simple invokestatic instruction properly" $ property $ do
        ([inst], ConstantPoolState constants bms) <-
            runConv
                [ InvokeStatic
                    (ClassInfoType "java.lang.String")
                    "charAt"
                    (MethodDescriptor [PrimitiveFieldType JInt] (TypeReturn (PrimitiveFieldType JChar)))
                ]
        constants `shouldContain` Raw.UTF8Info "java/lang/String"
        constants `shouldContain` Raw.UTF8Info "charAt"
        constants `shouldContain` Raw.UTF8Info "(I)C"

        bms === []

        indexOfMethodRef <- findCPIndex (\case MethodRefInfo _ _ -> True; _ -> False) constants
        inst === Raw.InvokeStatic (fromIntegral indexOfMethodRef)

    it "Converts a simple ldc instruction properly" $ property $ do
        ([inst], ConstantPoolState constants bms) <- runConv [LDC $ LDCString "hello"]
        constants `shouldContain` Raw.UTF8Info "hello"
        bms === []
        indexOfInteger <- findCPIndex (\case StringInfo _ -> True; _ -> False) constants
        inst === Raw.LDC_W (fromIntegral indexOfInteger)

    it "Loads any long with ldc2_w" $ property $ do
        l <- forAll $ Gen.int64 Range.linearBounded
        ([inst], ConstantPoolState constants _) <- runConv [LDC $ LDCLong l]
        let bits = fromIntegral l :: Word64
        toList constants === [LongInfo (fromIntegral (bits `shiftR` 32)) (fromIntegral bits), WidePadding 1]
        inst === Raw.LDC2_W 1

    it "Loads any double with ldc2_w, preserving its bits" $ property $ do
        bits <- forAll $ Gen.word64 Range.linearBounded
        ([inst], ConstantPoolState constants _) <- runConv [LDC $ LDCDouble (castWord64ToDouble bits)]
        toList constants === [DoubleInfo (fromIntegral (bits `shiftR` 32)) (fromIntegral bits), WidePadding 1]
        inst === Raw.LDC2_W 1

    it "Gives long and double constants two constant pool slots each" $ property $ do
        (insts, ConstantPoolState constants _) <-
            runConv [LDC $ LDCLong 1, LDC $ LDCDouble 1.5, LDC $ LDCLong 1, LDC $ LDCString "x"]
        insts === [Raw.LDC2_W 1, Raw.LDC2_W 3, Raw.LDC2_W 1, Raw.LDC_W 6]
        toList constants
            === [LongInfo 0 1, WidePadding 1, DoubleInfo 0x3FF80000 0, WidePadding 3, UTF8Info "x", StringInfo 5]

    it "Picks the shortest encoding for long and double loads, stores and returns" $ property $ do
        (insts, _) <-
            runConv [LLoad 3, LLoad 4, LLoad 256, LStore 0, LStore 255, LStore 256, LReturn]
        insts
            === [Raw.LLoad3, Raw.LLoad 4, Raw.Wide1 22 256, Raw.LStore0, Raw.LStore 255, Raw.Wide1 55 256, Raw.LReturn]
        (doubles, _) <-
            runConv [DLoad 0, DLoad 4, DLoad 256, DStore 3, DStore 255, DStore 256, DReturn]
        doubles
            === [Raw.DLoad0, Raw.DLoad 4, Raw.Wide1 24 256, Raw.DStore3, Raw.DStore 255, Raw.Wide1 57 256, Raw.DReturn]

    it "Converts long arithmetic to single byte instructions" $ property $ do
        let (l, _, _) = runPureEff $ runCodeBuilder newLabel
        (insts, _) <-
            runConv
                [Goto l, LAdd, LSub, LMul, LDiv, LRem, LNeg, LAnd, LOr, LXor, LShl, LShr, LUShr, LCmp, Label l, Return]
        NE.toList insts
            === [ Raw.Goto 16
                , Raw.LAdd
                , Raw.LSub
                , Raw.LMul
                , Raw.LDiv
                , Raw.LRem
                , Raw.LNeg
                , Raw.LAnd
                , Raw.LOr
                , Raw.LXor
                , Raw.LShl
                , Raw.LShr
                , Raw.LUShr
                , Raw.LCmp
                , Raw.Return
                ]

    it "Accounts for long and double instruction sizes in jump offsets" $ property $ do
        let (l, _, _) = runPureEff $ runCodeBuilder newLabel
        (insts, _) <-
            runConv
                [ Goto l
                , LLoad 0
                , LStore 4
                , LStore 256
                , DLoad 0
                , DStore 4
                , DLoad 256
                , LReturn
                , DReturn
                , Label l
                , Return
                ]
        NE.head insts === Raw.Goto 19

    it "Converts a simple indy instruction properly" $ property $ do
        ([inst], ConstantPoolState constants bms) <-
            runConv
                [ InvokeDynamic
                    ( BootstrapMethod
                        ( MHInvokeStatic
                            ( MethodRef
                                (ClassInfoType "java/lang/Object")
                                "equals"
                                (MethodDescriptor [ObjectFieldType "java/lang/Object"] (TypeReturn (PrimitiveFieldType JBoolean)))
                            )
                        )
                        [BMStringArg "Hello"]
                    )
                    "foo"
                    (MethodDescriptor [PrimitiveFieldType JInt] (TypeReturn (PrimitiveFieldType JChar)))
                ]
        constants `shouldContain` Raw.UTF8Info "foo"
        constants `shouldContain` Raw.UTF8Info "(I)C"

        indexOfMethodHandle <- findCPIndex (\case MethodHandleInfo _ _ -> True; _ -> False) constants
        indexOfIndy <- findCPIndex (\case InvokeDynamicInfo _ _ -> True; _ -> False) constants
        strArgIndex <- findCPIndex (\case StringInfo _ -> True; _ -> False) constants

        bms === IM.singleton (Raw.BootstrapMethod (fromIntegral indexOfMethodHandle) [fromIntegral strArgIndex])
        inst === Raw.InvokeDynamic (fromIntegral indexOfIndy)

    it "Handles duplicate / conflicting access flags properly" $ do
        let (classFile, ()) = runPureEff $ runClassBuilder "Test" java8 $ do
                addAccessFlag CInterface
                addAccessFlag CEnum
        converted <- shouldBeRight (convert classFile)

        converted.accessFlags `shouldBe` accessFlag_ENUM -- later flag should win

findCPIndex :: MonadTest m => (a -> Bool) -> IM.IndexedMap a -> m Word32
findCPIndex pred cp = fmap IM.indexValue $ shouldBeJust $ IM.lookupIndexWhere pred cp

frameAnalysis :: SpecWith ()
frameAnalysis = describe "Stack Map Frame Analysis" $ do
    it "Tracks stack height correctly for arbitrary linear sequences" $ property $ do
        ops <-
            forAll $
                Gen.filter (validStackFlow 0) $
                    Gen.list (Range.linear 0 50) (Gen.element @[] [1, -1])

        let (_, _, code) = runPureEff $ runCodeBuilder $ do
                mapM_ modifyStack ops
                emit Return
        let blocks = splitIntoBasicBlocks code
        let top = topFrame jloName [MStatic] (MethodDescriptor [] VoidReturn)
        endFrame <- evalEither $ analyseBlockDiff top (NE.head blocks)

        -- The final stack height should be the sum of all operations
        length endFrame.stack === sum ops

-- | Emits an arbitrary operation that changes the stack by the given amount
modifyStack :: CodeBuilder :> r => Int -> Eff r ()
modifyStack 1 = emit $ LDC (LDCInt 1)
modifyStack (-1) = emit $ IStore 0
modifyStack _ = pure ()

-- | Checks if a sequence of stack operations is valid, i.e. it never goes negative at any point
validStackFlow :: Int -> [Int] -> Bool
validStackFlow currentDepth [] = currentDepth >= 0
validStackFlow currentDepth (x : xs)
    | currentDepth < 0 = False
    | otherwise = validStackFlow (currentDepth + x) xs
