module Move.TranslationsMSL.IRConversionSpec (spec) where

import Control.Exception (ErrorCall (ErrorCall), evaluate)
import Control.Monad.State (evalState, runState)
import Data.Generics.Uniplate.Data (universeBi)
import Data.List (isPrefixOf)
import IRSpecificationLang.IR_AST
import Move.AST
import Move.Lexer (scan)
import Move.Loader.Loader (loadToml)
import Move.Parser (parse)
import Move.Translations.Utils (annotateBindingsWithUUID)
import Move.TranslationsMSL.IRConversion (convertSpecsToIR)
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
parseFixture n = parse . scan <$> readFile ("test/Move/TranslationsMSL/files/IRConversionSpec_" ++ show n ++ ".move")

-- |
-- Runs the MSL passes preceding `convertSpecsToIR` (as `mslTranspiler` does), up to `rewriteImplications`
runUpToImplications :: [Root] -> [Root]
runUpToImplications roots =
  let (annotated, uuid) = runState (mapM annotateBindingsWithUUID $ inlineSpecSchemas $ stripMoveFunctions $ map annotateSpecBlocks roots) 0
   in rewriteImplications $ translatePolymorphismInSpecs $ rewriteMSLBuiltinsAsIR $ evalState (translateTParamsInSpecs annotated) uuid

-- |
-- Runs the MSL passes up to `convertSpecsToIR` on the given sources, and fully evaluates the result,
-- so that the errors of the pass surface
runOnSources :: [String] -> IO Int
runOnSources sources = evaluate $ length $ show $ convertSpecsToIR $ runUpToImplications $ map (parse . scan) sources

-- |
-- Checks that the given error is an `ErrorCall` whose message starts with the given prefix
errorStartingWith :: String -> ErrorCall -> Bool
errorStartingWith prefix (ErrorCall msg) = prefix `isPrefixOf` msg

testConvertSpecsToIR :: Spec
testConvertSpecsToIR = describe "Tests the function `convertSpecsToIR`" $ do
  it "Converts the spec block of a script, compiling its expressions with the IR states, and skips the modules" $ do
    moduleRoot <- parseFixture 0
    scriptRoot <- parseFixture 1
    expectedStr <- readFile "test/Move/TranslationsMSL/files/IRConversionSpec_2.txt"

    -- The module comes first and gives no `IRRoot`. In `spec deposit`: `let` with (s_i, s_i), `let post` with
    -- (s_i, s_f); each `aborts_if` negated with (s_i, s_i), parenthesised if compound; `ensures` with (s_i, s_f),
    -- `old` replacing s_f by s_i and parenthesised if compound (also nested, and in the `publish` desugaring);
    -- `global` / `exists` as `global_IR(s, tw_coin_type, addr)` / `exists_IR(..)`, the downcast of `global` kept;
    -- `modifies` dropped
    convertSpecsToIR (runUpToImplications [moduleRoot, scriptRoot]) `shouldBe` read expectedStr

  it "Converts no module, so a project of modules only gives no IR root" $ do
    moduleRoot <- parseFixture 0
    convertSpecsToIR (runUpToImplications [moduleRoot]) `shouldBe` []

  it "Names the IR roots script_<i>, counting the scripts only from 0, with no import and no struct yet" $ do
    let moduleStr = "module NamedAddr::M { struct R has key { v: u64 } }"
        script = "script { fun f() { abort 0 } spec f { ensures true; } }"
        irRoots = convertSpecsToIR $ runUpToImplications $ map (parse . scan) [script, moduleStr, script, script]
    map irRootIdentifier irRoots `shouldBe` map Identifier ["script_0", "script_1", "script_2"]
    map irRootImports irRoots `shouldBe` [[], [], []]
    map irRootNamedStructs irRoots `shouldBe` [[], [], []]

  it "Keeps the lets in the order of the spec block, and the scripts in the order of the input" $ do
    let first = "script { fun first(a: u64) { abort 0 } spec first { let x = a; ensures x == a; let post y = x; let z = y; } }"
        second = "script { fun second() { abort 0 } spec second { ensures true; } }"
        irRoots = convertSpecsToIR $ runUpToImplications $ map (parse . scan) [first, second]
    map (map specIRIdentifier . irRootSpecifications) irRoots `shouldBe` [[Identifier "first"], [Identifier "second"]]
    map specIRLetIdentifier (concatMap specIRLets $ concatMap irRootSpecifications irRoots) `shouldBe` map Identifier ["x", "y", "z"]

  it "Takes the type parameters from the target function, renamed, in order, without phantom flags and abilities" $ do
    let moduleStr = "module NamedAddr::M { struct R<phantom T> has key { v: u64 } }"
        scriptStr = "script { use NamedAddr::M; fun f<T: key + store, phantom CoinType>(a: address) { abort 0 } spec f { ensures exists<M::R<CoinType>>(a); } }"
        specs = concatMap irRootSpecifications $ convertSpecsToIR $ runUpToImplications $ map (parse . scan) [moduleStr, scriptStr]
        typeParams = map Identifier ["tw_t", "tw_coin_type"]
    map specIRTypeParams specs `shouldBe` [typeParams]
    -- Each type parameter has its witness parameter, appended after the function parameters in the same order
    map specIRParameters specs
      `shouldBe` [ IRSpecificationParameter (Identifier "a", TypeConstructor (LocalNameAccessChain (Identifier "address")) [])
                     : [IRSpecificationParameter (tp, IntermediateTypeWitnessType) | tp <- typeParams]
                 ]

  it "Gives no type parameters to the spec of a non-generic function" $ do
    let specs = concatMap irRootSpecifications $ convertSpecsToIR $ runUpToImplications [parse $ scan "script { fun f(a: u64) { abort 0 } spec f { ensures a == a; } }"]
    map specIRTypeParams specs `shouldBe` [[]]

  it "Throws an error on a parameter named as a reserved state" $ do
    runOnSources ["script { fun f(s_i: u64) { abort 0 } spec f { ensures s_i == s_i; } }"]
      `shouldThrow` errorCall "The spec block of Identifier \"f\" binds a reserved name: Identifier \"s_i\""

  it "Throws an error on a let named as a reserved state" $ do
    runOnSources ["script { fun f(a: u64) { abort 0 } spec f { let post s_f = a; ensures s_f == a; } }"]
      `shouldThrow` errorCall "The spec block of Identifier \"f\" binds a reserved name: Identifier \"s_f\""

  it "Throws an error on a parameter or a let named `result`" $ do
    runOnSources ["script { fun f(result: u64) { abort 0 } spec f { ensures true; } }"]
      `shouldThrow` errorCall "The spec block of Identifier \"f\" binds a reserved name: Identifier \"result\""
    runOnSources ["script { fun f(a: u64) { abort 0 } spec f { let result = a; ensures true; } }"]
      `shouldThrow` errorCall "The spec block of Identifier \"f\" binds a reserved name: Identifier \"result\""

  it "Throws an error on a read of `result`, also in a field access" $ do
    let moduleStr = "module NamedAddr::M { struct R has key { v: u64 } }"
        scriptStr = "script { use NamedAddr::M; fun f(a: u64): M::R { abort 0 } spec f { ensures result.v == a; } }"
    runOnSources [moduleStr, scriptStr]
      `shouldThrow` errorCall "The spec block of Identifier \"f\" reads a reserved name: Identifier \"result\""

  it "Throws an error on a read of `result` in every kind of member, also under `old`" $ do
    let moduleStr = "module NamedAddr::M { struct R has key { v: u64 } }"
        -- Each spec reads `result` (an address) in a different position: `aborts_if`, the right value of a `let`,
        -- a `let post`, under `old`, and inside `modifies` (dropped by the conversion, but checked)
        specs =
          [ "aborts_if result == a;",
            "let x = result; ensures x == a;",
            "let post x = global<M::R>(result).v; ensures x == 0;",
            "ensures old(exists<M::R>(result));",
            "modifies global<M::R>(result);"
          ]
        scriptOf body = "script { use NamedAddr::M; fun f(a: address): address { abort 0 } spec f { " ++ body ++ " } }"
    mapM_
      ( \body ->
          runOnSources [moduleStr, scriptOf body]
            `shouldThrow` errorCall "The spec block of Identifier \"f\" reads a reserved name: Identifier \"result\""
      )
      specs

  it "Throws an error on a read of a reserved state name in an `aborts_if`" $ do
    runOnSources ["script { fun f(a: u64) { abort 0 } spec f { aborts_if s_i > a; } }"]
      `shouldThrow` errorCall "The spec block of Identifier \"f\" reads a reserved name: Identifier \"s_i\""

  it "Accepts a struct field named `result`, which is not a variable" $ do
    let moduleStr = "module NamedAddr::M { struct R has key { result: u64 } }"
        scriptStr = "script { use NamedAddr::M; fun f(a: address) { abort 0 } spec f { ensures global<M::R>(a).result == 0; } }"
        irRoots = convertSpecsToIR $ runUpToImplications $ map (parse . scan) [moduleStr, scriptStr]
    map (map specIRIdentifier . irRootSpecifications) irRoots `shouldBe` [[Identifier "f"]]

  it "Does not check the spec blocks of the modules, which may read `result`" $ do
    let moduleStr = "module NamedAddr::M { fun g(a: u64): u64 { abort 0 } spec g { ensures result == a; } }"
    convertSpecsToIR (runUpToImplications [parse $ scan moduleStr]) `shouldBe` []

  it "Throws an error on a read of a reserved state name not bound by the spec" $ do
    runOnSources ["script { fun f(a: u64) { abort 0 } spec f { ensures s_f == a; } }"]
      `shouldThrow` errorCall "The spec block of Identifier \"f\" reads a reserved name: Identifier \"s_f\""

  it "Throws an error on a function spec block without target function annotations" $ do
    evaluate (length $ show $ convertSpecsToIR [parse $ scan "script { spec f { ensures true; } }"])
      `shouldThrow` errorCall "Spec block target function not annotated (run `annotateSpecBlocks` first): Identifier \"f\""

  it "Throws an error on an `include` left in a spec block (schemas must be inlined first)" $ do
    let roots = map annotateSpecBlocks [parse $ scan "script { fun f() { abort 0 } spec f { include S; } }"]
    evaluate (length $ show $ convertSpecsToIR roots)
      `shouldThrow` errorStartingWith "Unsupported member of the spec block of Identifier \"f\" found by `convertSpecsToIR`: SpecBlockMemberInclude"

  it "Converts the four scripts of the Bet project, leaving no MSL node in them" $ do
    (sourceFiles, _) <- loadToml "test/Bet/Move.toml"

    let beforeIR = runUpToImplications $ map snd sourceFiles
        irRoots = convertSpecsToIR beforeIR
        specs = concatMap irRootSpecifications irRoots
        scriptSpecBlocks = [b | RScript script <- beforeIR, b@SpecBlock {} <- universeBi script]
        -- The `ensures` and `aborts_if` of the script spec blocks, i.e. the conditions kept by the conversion
        keptConditions = [k | SpecCondition {specConditionKind = k} <- universeBi scriptSpecBlocks, k /= SpecConditionModifies]
        isMslNode IntermediateMSLGlobal {} = True
        isMslNode IntermediateMSLOld {} = True
        isMslNode IntermediateExists {} = True
        isMslNode _ = False
        calledNames = [i | PositionalStructExprOrFunctionCall {pseofcNameAccessChain = LocalNameAccessChain i} <- universeBi specs]
        stateParameter name = IRSpecificationParameter (Identifier name, IntermediateTypeState)

    length irRoots `shouldBe` 4
    map specIRIdentifier specs `shouldMatchList` map Identifier ["init_round", "join_round", "timeout_round", "win_round"]
    map specIRTypeParams specs `shouldBe` replicate 4 [Identifier "tw_coin_type"]
    map specIRStateIdentifiers specs `shouldBe` replicate 4 (stateParameter "s_i", stateParameter "s_f")
    length (concatMap specIRConditions specs) `shouldBe` length keptConditions
    filter isMslNode (universeBi specs) `shouldBe` []
    Identifier "global_IR" `elem` calledNames `shouldBe` True
    Identifier "exists_IR" `elem` calledNames `shouldBe` True

spec :: Spec
spec = testConvertSpecsToIR
