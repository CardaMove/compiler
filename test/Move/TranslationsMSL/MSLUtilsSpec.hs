module Move.TranslationsMSL.MSLUtilsSpec (spec) where

import Control.Exception (ErrorCall (ErrorCall), evaluate)
import Data.List (isPrefixOf)
import Control.Monad.State (evalState, runState)
import Data.Generics.Uniplate.Data (universeBi)
import Move.AST
import Move.Lexer (scan)
import Move.Loader.Loader (loadToml)
import Move.Parser (parse)
import Move.Translations.Utils (annotateBindingsWithUUID)
import Move.TranslationsMSL.MSLUtils (rewriteMSLBuiltinsAsIR)
import Move.TranslationsMSL.PreProcessingMSL (annotateSpecBlocks, stripMoveFunctions)
import Move.TranslationsMSL.SpecInlining (inlineSpecSchemas)
import Move.TranslationsMSL.TypeWitnessMSL (translateTParamsInSpecs)
import Test.Hspec

-- |
-- Runs the MSL passes preceding `rewriteMSLBuiltinsAsIR` (as `mslTranspiler` does), then `rewriteMSLBuiltinsAsIR`
runUpToBuiltins :: [Root] -> [Root]
runUpToBuiltins roots =
  let (annotated, uuid) = runState (mapM annotateBindingsWithUUID $ inlineSpecSchemas $ stripMoveFunctions $ map annotateSpecBlocks roots) 0
   in rewriteMSLBuiltinsAsIR $ evalState (translateTParamsInSpecs annotated) uuid

-- |
-- Runs the MSL passes up to `rewriteMSLBuiltinsAsIR` on a single module given as source text,
-- and fully evaluates the result, so that the errors of the pass surface
runOnSource :: String -> IO Int
runOnSource moduleStr = evaluate $ length $ show $ runUpToBuiltins [parse $ scan moduleStr]

-- | The names of the MSL built-ins
builtinNames :: [Identifier]
builtinNames = map Identifier ["global", "exists", "publish", "remove", "old"]

-- |
-- Returns the spec block of the given target function in the given roots (the first one found)
specOf :: String -> [Root] -> SpecBlock
specOf name roots = head [b | b@SpecBlock {specBlockTarget = SpecBlockTargetFunction (Identifier n) _} <- universeBi roots, n == name]

testRewriteMSLBuiltinsAsIR :: Spec
testRewriteMSLBuiltinsAsIR = describe "Tests the function `rewriteMSLBuiltinsAsIR`" $ do
  it "Rewrites global, exists and old as intermediate nodes, and desugars publish and remove" $ do
    moduleStr <- readFile "test/Move/TranslationsMSL/files/MSLUtilsSpec_0.move"
    expectedStr <- readFile "test/Move/TranslationsMSL/files/MSLUtilsSpec_1.txt"

    -- `spec deposit`: `old(global<..>(addr).amount)` becomes `IntermediateMSLOld` (type `u64`) of a field access of an
    -- `IntermediateMSLGlobal`, `exists` becomes `IntermediateExists`, `publish` becomes
    -- `old(!exists) && global == v`, also `modifies` gets an `IntermediateMSLGlobal`; the witnesses are `tw_coin_type`.
    -- `spec plain`: same with closed types, `remove` becomes `old(exists) && !exists`
    runUpToBuiltins [parse $ scan moduleStr] `shouldBe` [read expectedStr]

  it "Throws an error on a spec schema (they must be inlined first)" $ do
    let moduleStr = "module NamedAddr::M { spec schema S<T> { x: u64; ensures x == x; } }"
    evaluate (length $ show $ rewriteMSLBuiltinsAsIR [parse $ scan moduleStr])
      `shouldThrow` errorCall "Spec schema found by `rewriteMSLBuiltinsAsIR` (run `inlineSpecSchemas` first): Identifier \"S\""

  it "Throws an error on a function spec block without target function annotations" $ do
    let moduleStr = "module NamedAddr::M { spec f { ensures true; } }"
    evaluate (length $ show $ rewriteMSLBuiltinsAsIR [parse $ scan moduleStr])
      `shouldThrow` errorCall "Spec block target function not annotated (run `annotateSpecBlocks` first): Identifier \"f\""

  it "Throws an error on a built-in call without its type witness" $ do
    -- `rewriteMSLBuiltinsAsIR` alone, without `translateTParamsInSpecs`: the witness is missing
    let moduleStr = "module NamedAddr::M { struct R has key { v: u64 } fun f(a: address) { abort 0 } spec f { ensures exists<R>(a); } }"
        roots = evalState (mapM annotateBindingsWithUUID $ map annotateSpecBlocks [parse $ scan moduleStr]) 0
    evaluate (length $ show $ rewriteMSLBuiltinsAsIR roots)
      `shouldThrow` (\(ErrorCall msg) -> "Found a call of the MSL built-in `exists` with invalid arguments (expected " `isPrefixOf` msg)

  it "Throws an error on a built-in call with a wrong number of type arguments" $ do
    let moduleStr = "module NamedAddr::M { struct R has key { v: u64 } fun f(a: address) { abort 0 } spec f { ensures exists(a); } }"
    -- Without type arguments, `translateTParamsInSpecs` adds no witness, and `inferExprType` is not involved
    runOnSource moduleStr `shouldThrow` (\(ErrorCall msg) -> "Found a call of the MSL built-in `exists` with invalid type arguments (expected " `isPrefixOf` msg)

  it "Throws an error on an `old` call with type arguments" $ do
    let moduleStr = "module NamedAddr::M { fun f(a: u64) { abort 0 } spec f { ensures old<u64>(a) == a; } }"
    runOnSource moduleStr `shouldThrow` (\(ErrorCall msg) -> "Found a call of the MSL built-in `old` with invalid arguments (expected " `isPrefixOf` msg)

  it "Leaves no call of a built-in in the specs of the Bet project, and desugars publish and remove" $ do
    (sourceFiles, _) <- loadToml "test/Bet/Move.toml"

    let rewritten = runUpToBuiltins $ map snd sourceFiles
        specBlocks = universeBi rewritten :: [SpecBlock]
        calledNames = [i | PositionalStructExprOrFunctionCall {pseofcNameAccessChain = LocalNameAccessChain i} <- universeBi specBlocks]
        isMslNode IntermediateMSLGlobal {} = True
        isMslNode IntermediateMSLOld {} = True
        isMslNode IntermediateExists {} = True
        isMslNode _ = False
        -- The `ensures` conditions of the spec of the given target function
        ensuresOf name = [e | SpecCondition {specConditionKind = SpecConditionEnsures, specConditionExpr = e} <- universeBi (specOf name rewritten)]
        isPublishDesugaring
          ( BinaryOpExprExpr
              ( And
                  (IntermediateExprExpr (IntermediateMSLOld (UnaryOpExpr (Negation (IntermediateExprExpr IntermediateExists {}))) _))
                  (BinaryOpExprExpr (Eq (IntermediateExprExpr IntermediateMSLGlobal {}) _))
                )
            ) = True
        isPublishDesugaring _ = False
        isRemoveDesugaring
          ( BinaryOpExprExpr
              ( And
                  (IntermediateExprExpr (IntermediateMSLOld (IntermediateExprExpr IntermediateExists {}) _))
                  (UnaryOpExpr (Negation (IntermediateExprExpr IntermediateExists {})))
                )
            ) = True
        isRemoveDesugaring _ = False

    length specBlocks `shouldBe` 12
    filter (`elem` builtinNames) calledNames `shouldBe` []
    filter isMslNode (universeBi specBlocks) `shouldNotBe` []
    -- `init_round` and `join_round` publish, `timeout_round` and `win_round` remove
    any isPublishDesugaring (ensuresOf "init_round") `shouldBe` True
    any isPublishDesugaring (ensuresOf "join_round") `shouldBe` True
    any isRemoveDesugaring (ensuresOf "timeout_round") `shouldBe` True
    any isRemoveDesugaring (ensuresOf "win_round") `shouldBe` True

spec :: Spec
spec = testRewriteMSLBuiltinsAsIR
