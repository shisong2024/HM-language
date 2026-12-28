{-# LANGUAGE OverloadedStrings #-}
module Interp.Builtin where

import Interp.Types

import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Sequence as Seq

builtinEnv :: Env 
builtinEnv = M.fromList
    [ ("#cons", VPrim "#cons" 2 [])
    , ("cons", VPrim "#cons" 2 [])
    , ("++", VPrim "++" 2 [])
    , ("uncons", VPrim "uncons" 1 [])
    , ("fromCode", VPrim "fromCode" 1 [])
    , ("intCompare", VPrim "intCompare" 2 [])
    , ("intToFloat", VPrim "intToFloat" 1 [])
    , ("floatToInt", VPrim "floatToInt" 1 [])
    , ("floatCompare", VPrim "floatCompare" 2 [])
    , ("intAdd", VPrim "intAdd" 2 [])
    , ("intMinus", VPrim "intMinus" 2 [])
    , ("intTimes", VPrim "intTimes" 2 [])
    , ("intNeg", VPrim "intNeg" 1 [])
    , ("intDiv", VPrim "intDiv" 2 [])
    , ("intMod", VPrim "intMod" 2 [])
    , ("intPow", VPrim "intPow" 2 [])
    , ("floatAdd", VPrim "floatAdd" 2 [])
    , ("floatMinus", VPrim "floatMinus" 2 [])
    , ("floatTimes", VPrim "floatTimes" 2 [])
    , ("floatNeg", VPrim "floatNeg" 1 [])
    , ("floatDiv", VPrim "floatDiv" 2 [])
    , ("floatPow", VPrim "floatPow" 2 [])
    , ("floatSqrt", VPrim "floatSqrt" 1 [])
    , ("floatExp", VPrim "floatExp" 1 [])
    , ("floatLog", VPrim "floatLog" 1 [])
    , ("floatPowF", VPrim "floatPowF" 2 [])
    , ("floatSin", VPrim "floatSin" 1 [])
    , ("floatCos", VPrim "floatCos" 1 [])
    , ("floatAtan2", VPrim "floatAtan2" 2 [])
    , ("floatShow", VPrim "floatShow" 1 [])
    , ("stringToFloat", VPrim "stringToFloat" 1 [])
    , ("putStr", VPrim "putStr" 1 [])
    , ("putStrLn", VPrim "putStrLn" 1 [])
    , ("readFileRaw", VOperation "FileIO" "readFileRaw")
    , ("writeFileRaw", VOperation "FileIO" "writeFileRaw")
    , ("$fieldErr", VPrim "$fieldErr" 2 [])
    ]

builtinTEnv :: TEnv
builtinTEnv = M.fromList
    [ ("#cons", consTy)
    , ("cons", consTy)
    , ("++", strAppTy)
    , ("uncons", unconsTy)
    , ("fromCode", fromCodeTy)
    , ("intCompare", intCompareTy)
    , ("intToFloat", intToFloatTy)
    , ("floatToInt", floatToIntTy)
    , ("floatCompare", floatCompareTy)
    , ("intAdd", intBinTy)
    , ("intMinus", intBinTy)
    , ("intTimes", intBinTy)
    , ("intNeg", intUnTy)
    , ("intDiv", intBinTy)
    , ("intMod", intBinTy)
    , ("intPow", intBinTy)
    , ("floatAdd", floatBinTy)
    , ("floatMinus", floatBinTy)
    , ("floatTimes", floatBinTy)
    , ("floatNeg", floatUnTy)
    , ("floatDiv", floatBinTy)
    , ("floatPow", floatPowTy)
    , ("floatSqrt", floatUnTy)
    , ("floatExp", floatUnTy)
    , ("floatLog", floatUnTy)
    , ("floatPowF", floatBinTy)
    , ("floatSin", floatUnTy)
    , ("floatCos", floatUnTy)
    , ("floatAtan2", floatBinTy)
    , ("floatShow", floatShowTy)
    , ("stringToFloat", stringToFloatTy)
    , ("putStr", outputTy)
    , ("putStrLn", outputTy)
    , ("readFileRaw", readFileTy)
    , ("writeFileRaw", writeFileTy)
    , ("$fieldErr", fieldErrTy)
    ]

outputTy :: S'
outputTy = Forall S.empty [] putStrOpTy

fieldErrTy :: S'
fieldErrTy = Forall (S.fromList [0, 1]) [] (pureFunc TString (pureFunc (TVar 0) (TVar 1)))

consTy :: S'
consTy = Forall (S.singleton 0) [] (pureFunc (TVar 0) (pureFunc (TList (TVar 0)) (TList (TVar 0))))

strAppTy :: S'
strAppTy = Forall S.empty [] (pureFunc TString (pureFunc TString TString))

unconsTy :: S'
unconsTy = Forall S.empty [] (pureFunc TString (TCon "Maybe" [TTuple [TInt, TString]]))

fromCodeTy :: S'
fromCodeTy = Forall S.empty [] (pureFunc TInt TString)

intCompareTy :: S'
intCompareTy = Forall S.empty [] (pureFunc TInt (pureFunc TInt TInt))

intToFloatTy :: S'
intToFloatTy = Forall S.empty [] (pureFunc TInt TFloat)

floatToIntTy :: S'
floatToIntTy = Forall S.empty [] (pureFunc TFloat TInt)

floatCompareTy :: S'
floatCompareTy = Forall S.empty [] (pureFunc TFloat (pureFunc TFloat TInt))

floatShowTy :: S'
floatShowTy = Forall S.empty [] (pureFunc TFloat TString)

stringToFloatTy :: S'
stringToFloatTy = Forall S.empty [] (pureFunc TString (TCon "Maybe" [TFloat]))

intBinTy :: S'
intBinTy = Forall S.empty [] (pureFunc TInt (pureFunc TInt TInt))

intUnTy :: S'
intUnTy = Forall S.empty [] (pureFunc TInt TInt)

floatBinTy :: S'
floatBinTy = Forall S.empty [] (pureFunc TFloat (pureFunc TFloat TFloat))

floatUnTy :: S'
floatUnTy = Forall S.empty [] (pureFunc TFloat TFloat)

floatPowTy :: S'
floatPowTy = Forall S.empty [] (pureFunc TFloat (pureFunc TInt TFloat))

readFileTy :: S'
readFileTy = Forall S.empty [] readFileOpTy

writeFileTy :: S'
writeFileTy = Forall S.empty [] writeFileOpTy

initSession :: Session
initSession = Session 
    { sTrace    = Seq.empty
    , sEnv      = builtinEnv
    , sTEnv     = builtinTEnv
    , sNext     = emptyCounter 0
    , sBatch    = ""
    , sDEnv     = emptyDEnv
    , sSyns     = M.empty
    , sFields   = M.empty
    , sFixities = M.empty
    , sImp      = []
    , sResume   = (0, S.empty)
    , sImports  = M.empty
    , sModAlias = M.empty
    , sBare     = M.empty
    }

emptyDEnv :: DEnv
emptyDEnv = DEnv (Right M.empty) M.empty M.empty S.empty (S.fromList ["Console", "FileIO"]) M.empty M.empty

emptyCounter :: Int -> Counter
emptyCounter n = Counter n M.empty [] Nothing M.empty S.empty S.empty S.empty [] Nothing

consoleEff :: Eff
consoleEff = Eff (S.singleton "Console") S.empty

fileEff :: Eff
fileEff = Eff (S.singleton "FileIO") S.empty

-- 内置宿主 effect 的操作签名：Console / FileIO 全项目只此一份。
-- 它同时喂两处——builtinTEnv（自由出现的 putStr / readFileRaw… 的类型）与
-- handler 推断（Interp.TypeCheck.Infer.inferHandler 里 Console/FileIO 的兜底
-- EffDecl）。此前两处各写各的字面量，readFileRaw 的返回类型因此漂移过：
-- handler 侧误标成 Either String Unit，而宿主实际返回文件内容
-- Either String String，导致 `handle FileIO` 里 readFileRaw 的续体拒绝字符串。
putStrOpTy :: T'
putStrOpTy = TFunc TString consoleEff (TCon "Unit" [])

readFileOpTy :: T'
readFileOpTy = TFunc TString fileEff (TCon "Either" [TString, TString])

writeFileOpTy :: T'
writeFileOpTy = TFunc (TTuple [TString, TString]) fileEff (TCon "Either" [TString, TCon "Unit" []])

consoleEffDecl :: EffDecl
consoleEffDecl = EffDecl "Console" [] [("putStr", putStrOpTy), ("putStrLn", putStrOpTy)]

fileIOEffDecl :: EffDecl
fileIOEffDecl = EffDecl "FileIO" [] [("readFileRaw", readFileOpTy), ("writeFileRaw", writeFileOpTy)]