module Move.TranslationsMSL.PolymorphismMSLSpec (spec) where

import Control.Exception (evaluate)
import Control.Monad.State (evalState, runState)
import Data.Generics.Uniplate.Data (universeBi)
import Move.AST
import Move.Lexer (scan)
import Move.Loader.Loader (loadToml)
import Move.Parser (parse)
import Move.Translations.Utils (annotateBindingsWithUUID)
import Move.TranslationsMSL.MSLUtils (rewriteMSLBuiltinsAsIR)
import Move.TranslationsMSL.PolymorphismMSL (translatePolymorphismInSpecs)
import Move.TranslationsMSL.PreProcessingMSL (annotateSpecBlocks, stripMoveFunctions)
import Move.TranslationsMSL.SpecInlining (inlineSpecSchemas)
import Move.TranslationsMSL.TypeWitnessMSL (translateTParamsInSpecs)
import Test.Hspec

-- |
-- Runs the MSL passes preceding `translatePolymorphismInSpecs` (as `mslTranspiler` does), then
-- `translatePolymorphismInSpecs`
runUpToPolymorphism :: [Root] -> [Root]
runUpToPolymorphism roots =
  let (annotated, uuid) = runState (mapM annotateBindingsWithUUID $ inlineSpecSchemas $ stripMoveFunctions $ map annotateSpecBlocks roots) 0
   in translatePolymorphismInSpecs $ rewriteMSLBuiltinsAsIR $ evalState (translateTParamsInSpecs annotated) uuid

testTranslatePolymorphismInSpecs :: Spec
testTranslatePolymorphismInSpecs = describe "Tests the function `translatePolymorphismInSpecs`" $ do
  it "Downcasts every global (except in modifies) and replaces the type parameters of the specs with Data" $ do
    moduleStr <- readFile "test/Move/TranslationsMSL/files/PolymorphismMSLSpec_0.move"
    expectedStr <- readFile "test/Move/TranslationsMSL/files/PolymorphismMSLSpec_1.txt"

    -- `spec deposit`: each `IntermediateMSLGlobal` is wrapped into `as_data(..) as Counter<Data>` (also inside `old` and
    -- in the `publish` desugaring), `exists` and `old` get no cast, `tw_coin_type` becomes `Data` in every type
    -- (type arguments, cast targets, struct literals, node types) but stays the witness variable, and the `modifies`
    -- keeps its plain `IntermediateMSLGlobal`. `spec plain`: same with the closed type `Box<u64>`, still cast
    runUpToPolymorphism [parse $ scan moduleStr] `shouldBe` [read expectedStr]

  it "Throws an error on a spec schema (they must be inlined first)" $ do
    let moduleStr = "module NamedAddr::M { spec schema S<T> { x: u64; ensures x == x; } }"
    evaluate (length $ show $ translatePolymorphismInSpecs [parse $ scan moduleStr])
      `shouldThrow` errorCall "Spec schema found by the MSL polymorphism pass (run `inlineSpecSchemas` first): Identifier \"S\""

  it "Casts every global of the Bet specs outside modifies, and leaves no type parameter in their types" $ do
    (sourceFiles, _) <- loadToml "test/Bet/Move.toml"

    let translated = runUpToPolymorphism $ map snd sourceFiles
        specBlocks = universeBi translated :: [SpecBlock]
        conditions = universeBi specBlocks :: [SpecCondition]
        modifiesExprs = [e | SpecCondition {specConditionKind = SpecConditionModifies, specConditionExpr = e} <- conditions]
        -- Every `IntermediateMSLGlobal`, those cast to their own type and those in a `modifies`
        globals = [g | g@IntermediateMSLGlobal {} <- universeBi specBlocks]
        castGlobals =
          [ g
            | Casting {castingExpr = IntermediateExprExpr (IntermediateAsData (IntermediateExprExpr g@(IntermediateMSLGlobal _ t _))), castingType} <- universeBi specBlocks,
              castingType == t
          ]
        isPlainGlobal (IntermediateExprExpr IntermediateMSLGlobal {}) = True
        isPlainGlobal _ = False
        -- What `as_data` wraps: only globals
        asDataArguments = [e | IntermediateAsData e <- universeBi specBlocks]
        -- The type constructor names of every type in the specs
        typeNames = [i | TypeConstructor (LocalNameAccessChain i) _ <- universeBi specBlocks]

    length specBlocks `shouldBe` 12
    modifiesExprs `shouldNotBe` []
    all isPlainGlobal modifiesExprs `shouldBe` True
    length castGlobals + length modifiesExprs `shouldBe` length globals
    all isPlainGlobal asDataArguments `shouldBe` True
    -- Bet's only type parameter, `CoinType`, renamed `tw_coin_type` by the type witness pass
    filter (== Identifier "tw_coin_type") typeNames `shouldBe` []
    IntermediateTypeData `elem` (universeBi specBlocks :: [Type]) `shouldBe` True

spec :: Spec
spec = testTranslatePolymorphismInSpecs
