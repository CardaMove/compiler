module Move.TranslationsMSL.TypeWitnessMSLSpec (spec) where

import Control.Exception (evaluate)
import Control.Monad.State (evalState, runState)
import Data.Generics.Uniplate.Data (universeBi)
import Move.AST
import Move.Lexer (scan)
import Move.Loader.Loader (loadToml)
import Move.Parser (parse)
import Move.Translations.Utils (annotateBindingsWithUUID)
import Move.TranslationsMSL.PreProcessingMSL (annotateSpecBlocks, stripMoveFunctions)
import Move.TranslationsMSL.SpecInlining (inlineSpecSchemas)
import Move.TranslationsMSL.TypeWitnessMSL (translateTParamsInSpecs)
import Test.Hspec

-- |
-- Runs the MSL passes preceding `translateTParamsInSpecs` (as `mslTranspiler` does), then the type witness pass,
-- continuing the UUID counter of `annotateBindingsWithUUID`
runUpToTypeWitness :: [Root] -> [Root]
runUpToTypeWitness roots =
  let (annotated, uuid) = runState (mapM annotateBindingsWithUUID $ inlineSpecSchemas $ stripMoveFunctions $ map annotateSpecBlocks roots) 0
   in evalState (translateTParamsInSpecs annotated) uuid

testTranslateTParamsInSpecs :: Spec
testTranslateTParamsInSpecs = describe "Tests the function `translateTParamsInSpecs`" $ do
  it "Adds a witness parameter per type parameter to the function specs, and a witness argument per type argument to the calls" $ do
    moduleStr <- readFile "test/Move/TranslationsMSL/files/TypeWitnessMSLSpec_0.move"
    expectedStr <- readFile "test/Move/TranslationsMSL/files/TypeWitnessMSLSpec_1.txt"

    -- `spec deposit`: the type parameters become `tw_coin_type` / `tw_other_type` everywhere, two witness parameters are
    -- appended (with the next free UUIDs), `global` / `exists` / `publish` / `remove` (also in `modifies`) get the witness
    -- of their type argument last, `old` and `address_of` get none. `spec plain` and the struct fields are unchanged,
    -- the struct type parameters are renamed
    runUpToTypeWitness [parse $ scan moduleStr] `shouldBe` [read expectedStr]

  it "Throws an error on a spec schema (they must be inlined first)" $ do
    let moduleStr = "module NamedAddr::M { spec schema S<T> { x: u64; ensures x == x; } }"
        rewritten = evalState (translateTParamsInSpecs [parse $ scan moduleStr]) 0

    evaluate (length $ show rewritten) `shouldThrow` errorCall "Spec schema found by the MSL type witness pass (run `inlineSpecSchemas` first): Identifier \"S\""

  it "Throws an error on a function spec block without target function annotations" $ do
    let moduleStr = "module NamedAddr::M { spec f { ensures true; } }"
        rewritten = evalState (translateTParamsInSpecs [parse $ scan moduleStr]) 0

    evaluate (length $ show rewritten) `shouldThrow` errorCall "Spec block target function not annotated (run `annotateSpecBlocks` first): Identifier \"f\""

  it "Leaves no type parameter name and no call without its witnesses in the Bet project" $ do
    (sourceFiles, _) <- loadToml "test/Bet/Move.toml"

    let rewritten = runUpToTypeWitness $ map snd sourceFiles
        specBlocks = universeBi rewritten :: [SpecBlock]
        annotations = [a | SpecBlock {specBlockTarget = SpecBlockTargetFunction _ (Just a)} <- specBlocks]
        calls = [c | c@PositionalStructExprOrFunctionCall {pseofcTypeArgs = _ : _} <- universeBi specBlocks]
        -- The trailing arguments of a call, one per type argument
        trailingArgs PositionalStructExprOrFunctionCall {pseofcTypeArgs, pseofcFields} = drop (length pseofcFields - length pseofcTypeArgs) pseofcFields
        isWitness (IntermediateExprExpr (IntermediateTypeWitnessExprExpr _)) = True
        isWitness _ = False

    -- Every spec of Bet targets a function with the single type parameter `CoinType`
    length annotations `shouldBe` 12
    map sbtpFunctionTypeParameters annotations `shouldBe` replicate 12 [TypeParameter False (Identifier "tw_coin_type") []]
    map (parameterIdentifier . last . sbtfFunctionParameters) annotations `shouldBe` replicate 12 (Identifier "tw_coin_type")
    filter (== Identifier "CoinType") (universeBi specBlocks) `shouldBe` []
    -- Every call with type arguments in the specs is a built-in, and has its witnesses
    filter (`notElem` map Identifier ["global", "exists", "publish", "remove"]) [i | PositionalStructExprOrFunctionCall {pseofcNameAccessChain = LocalNameAccessChain i} <- calls] `shouldBe` []
    all (all isWitness . trailingArgs) calls `shouldBe` True

spec :: Spec
spec = testTranslateTParamsInSpecs
