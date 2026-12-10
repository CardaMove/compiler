module Move.TranslationsMSL.ImplicationsSpec (spec) where

import Control.Monad.State (evalState, runState)
import Data.Generics.Uniplate.Data (universeBi)
import Move.AST
import Move.Lexer (scan)
import Move.Loader.Loader (loadToml)
import Move.Parser (parse)
import Move.Translations.Utils (annotateBindingsWithUUID)
import Move.TranslationsMSL.Implications (rewriteImplications)
import Move.TranslationsMSL.MSLUtils (rewriteMSLBuiltinsAsIR)
import Move.TranslationsMSL.PolymorphismMSL (translatePolymorphismInSpecs)
import Move.TranslationsMSL.PreProcessingMSL (annotateSpecBlocks, stripMoveFunctions)
import Move.TranslationsMSL.SpecInlining (inlineSpecSchemas)
import Move.TranslationsMSL.TypeWitnessMSL (translateTParamsInSpecs)
import Test.Hspec

-- |
-- Parses the given fixture file of this module (one root)
parseFixture :: Int -> IO Root
parseFixture n = parse . scan <$> readFile ("test/Move/TranslationsMSL/files/ImplicationsSpec_" ++ show n ++ ".move")

-- |
-- Runs the MSL passes preceding `rewriteImplications` (as `mslTranspiler` does), up to `translatePolymorphismInSpecs`
runUpToPolymorphism :: [Root] -> [Root]
runUpToPolymorphism roots =
  let (annotated, uuid) = runState (mapM annotateBindingsWithUUID $ inlineSpecSchemas $ stripMoveFunctions $ map annotateSpecBlocks roots) 0
   in translatePolymorphismInSpecs $ rewriteMSLBuiltinsAsIR $ evalState (translateTParamsInSpecs annotated) uuid

-- |
-- Returns the implications left in the given roots
implicationsIn :: [Root] -> [BinaryOpExpr]
implicationsIn roots = [e | e@(Implies _ _) <- universeBi roots]

testRewriteImplications :: Spec
testRewriteImplications = describe "Tests the function `rewriteImplications`" $ do
  -- The expected fixtures are compared with their parentheses (`CommaExpr [e]`), since the pass adds them
  it "Rewrites `p ==> q` as `!(p) || q` in ensures, aborts_if, lets and schemas, from the inside out" $ do
    input <- parseFixture 0
    expected <- parseFixture 1
    implicationsIn [input] `shouldNotBe` []
    rewriteImplications [input] `shouldBe` [expected]
    implicationsIn (rewriteImplications [input]) `shouldBe` []

  it "Lowers the implications created by `inlineSpecSchemas` for `include p ==> S`, with the premise parenthesised" $ do
    input <- parseFixture 2
    expected <- parseFixture 3
    rewriteImplications (inlineSpecSchemas [input]) `shouldBe` [expected]

  it "Leaves the Bet specs unchanged after the MSL passes up to polymorphism, with no implication left" $ do
    (sourceFiles, _) <- loadToml "test/Bet/Move.toml"
    let translated = runUpToPolymorphism $ map snd sourceFiles
        rewritten = rewriteImplications translated
    rewritten `shouldBe` translated
    implicationsIn rewritten `shouldBe` []

spec :: Spec
spec = testRewriteImplications
