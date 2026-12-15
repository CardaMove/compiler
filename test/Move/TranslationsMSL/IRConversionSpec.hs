module Move.TranslationsMSL.IRConversionSpec (spec) where

import Control.Exception (ErrorCall (ErrorCall), evaluate)
import Control.Monad.State (evalState, runState)
import Data.Generics.Uniplate.Data (transformBi, universeBi)
import Data.List (isPrefixOf)
import qualified Data.Map as Map
import IRSpecificationLang.IR_AST
import Move.AST
import Move.Lexer (scan)
import Move.Loader.Loader (AddrAssociations, loadToml)
import Move.Parser (parse)
import Move.Translations.Utils (annotateBindingsWithUUID, aptosFrameworkLibAddress, utilsLibAddress)
import Move.TranslationsMSL.IRConversion (convertSpecsToIR)
import Move.TranslationsMSL.Implications (rewriteImplications)
import Move.TranslationsMSL.MSLUtils (rewriteMSLBuiltinsAsIR)
import Move.TranslationsMSL.PolymorphismMSL (translatePolymorphismInSpecs)
import Move.TranslationsMSL.PostProcessingMSL (postProcessRootsMSL)
import Move.TranslationsMSL.PreProcessingMSL (annotateSpecBlocks, stripMoveFunctions)
import Move.TranslationsMSL.SpecInlining (inlineSpecSchemas)
import Move.TranslationsMSL.TypeWitnessMSL (translateTParamsInSpecs)
import Test.Hspec

-- |
-- Parses the given fixture file of this module (one root)
parseFixture :: Int -> IO Root
parseFixture n = parse . scan <$> readFile ("test/Move/TranslationsMSL/files/IRConversionSpec_" ++ show n ++ ".move")

-- | The address table of the fixtures: a hex address and a decimal one
fixtureAddresses :: AddrAssociations
fixtureAddresses = Map.fromList [(Identifier "NamedAddr", LiteralIntHex "0xAB"), (Identifier "OtherAddr", LiteralIntDec 42)]

-- |
-- Runs the MSL passes preceding `convertSpecsToIR` (as `mslTranspiler` does), up to `postProcessRootsMSL`, with the
-- given address table
runUpToPostProcessingWith :: AddrAssociations -> [Root] -> [Root]
runUpToPostProcessingWith addrAssoc roots =
  let (annotated, uuid) = runState (mapM annotateBindingsWithUUID $ inlineSpecSchemas $ stripMoveFunctions $ map annotateSpecBlocks roots) 0
   in postProcessRootsMSL addrAssoc $ rewriteImplications $ translatePolymorphismInSpecs $ rewriteMSLBuiltinsAsIR $ evalState (translateTParamsInSpecs annotated) uuid

-- | `runUpToPostProcessingWith` with the address table of the fixtures
runUpToPostProcessing :: [Root] -> [Root]
runUpToPostProcessing = runUpToPostProcessingWith fixtureAddresses

-- | Converts the given sources, after the preceding passes
convertSources :: [String] -> [IRRoot]
convertSources = convertSpecsToIR . runUpToPostProcessing . map (parse . scan)

-- |
-- Runs the MSL passes up to `convertSpecsToIR` on the given sources, and fully evaluates the result,
-- so that the errors of the pass surface
runOnSources :: [String] -> IO Int
runOnSources sources = evaluate $ length $ show $ convertSources sources

-- |
-- Checks that the given error is an `ErrorCall` whose message starts with the given prefix
errorStartingWith :: String -> ErrorCall -> Bool
errorStartingWith prefix (ErrorCall msg) = prefix `isPrefixOf` msg

testConvertSpecsToIR :: Spec
testConvertSpecsToIR = describe "Tests the function `convertSpecsToIR`" $ do
  it "Converts a module (structs, no spec) and the spec block of a script, compiling its expressions with the IR states" $ do
    moduleRoot <- parseFixture 0
    scriptRoot <- parseFixture 1
    expectedStr <- readFile "test/Move/TranslationsMSL/files/IRConversionSpec_2.txt"

    -- The module comes first: `module_0xab_irconversion`, its two structs, its spec skipped. The script `script_0`
    -- imports it (its names written `module_0xab_irconversion.Counter`, in casts and struct literals too), with
    -- `module_utils_signer_utils` (`address_of_IR`) among its imports. In `spec deposit`: `let` with (s_i, s_i), `let post` with
    -- (s_i, s_f); each `aborts_if` negated with (s_i, s_i), parenthesised if compound; `ensures` with (s_i, s_f),
    -- `old` replacing s_f by s_i and parenthesised if compound (also nested, and in the `publish` desugaring);
    -- `global` / `exists` as `global_IR(addr, tw, s)` / `exists_IR(..)` (tw: witness of the struct), the downcast of `global` kept;
    -- `modifies` dropped
    convertSpecsToIR (runUpToPostProcessing [moduleRoot, scriptRoot]) `shouldBe` read expectedStr

  it "Converts every script and module in input order, naming the scripts script_<i> (scripts only, from 0)" $ do
    let moduleStr = "module NamedAddr::M { struct R has key { v: u64 } }"
        otherStr = "module OtherAddr::Other { struct T has key { v: u64 } }"
        script = "script { fun f() { abort 0 } spec f { ensures true; } }"
        irRoots = convertSources [script, moduleStr, script, otherStr, script]
    map irRootIdentifier irRoots `shouldBe` map Identifier ["script_0", "module_0xab_m", "script_1", "module_42_other", "script_2"]
    map (length . irRootSpecifications) irRoots `shouldBe` [1, 0, 1, 0, 1]
    map (map irNamedStructIdentifier . irRootNamedStructs) irRoots `shouldBe` [[], [Identifier "R"], [], [Identifier "T"], []]

  it "Imports the modules of the project and of the library alike, as module_<address>_<module>" $ do
    let libStr = "module NamedAddr::Lib { struct S has key, store { v: u64 } }"
        mainStr =
          "module OtherAddr::Main { use NamedAddr::Lib::{S}; use aptos_framework::coin::{Coin}; use aptos_framework::timestamp; "
            ++ "struct Own has key { s: S, c: Coin<u64> } fun f(a: address) { abort 0 } "
            ++ "spec f { ensures exists<timestamp::CurrentTimeMicroseconds>(@aptos_framework); } }"
        irRoots = convertSources [libStr, mainStr]
    map irRootIdentifier irRoots `shouldBe` map Identifier ["module_0xab_lib", "module_42_main"]
    -- Named library addresses keep their name; the timestamp module is imported by the (skipped) spec only through
    -- its qualified chain, so post processing still imports it
    map irRootImports irRoots `shouldBe` [[], map Identifier ["module_aptos_framework_timestamp", "module_utils_coin_utils", "module_0xab_lib"]]

  it "Writes the names of other roots as module_<address>_<module>.x, in expressions and types; local names and witnesses unchanged" $ do
    let libStr = "module NamedAddr::Lib { struct S<T> has key, store { v: T } struct P has key { p: u64 } }"
        mainStr =
          "module OtherAddr::Main { use NamedAddr::Lib::{Self, S}; struct Own has key { s: S<u64>, o: Lib::P } "
            ++ "struct Wrap has key { w: Own } }"
        scriptStr =
          "script { use NamedAddr::Lib; use OtherAddr::Main; fun g<CoinType>(a: address) { abort 0 } "
            ++ "spec g { ensures global<Lib::S<CoinType>>(a).v == global<Main::Own>(a).s.v; "
            ++ "ensures global<Main::Own>(a) == Main::Own { s: Lib::S<u64> { v: 0 }, o: Lib::P { p: 1 } }; } }"
        irRoots = convertSources [libStr, mainStr, scriptStr]
        lib = Identifier "module_0xab_lib"
        main = Identifier "module_42_main"
        structTy root ident args = TypeConstructor (AliasedNameAccessChain root (Identifier ident)) args
        u64 = TypeConstructor (LocalNameAccessChain (Identifier "u64")) []
    -- Struct field types: a name of another root qualified, a name of the own module local
    map irRootNamedStructs (drop 1 $ take 2 irRoots)
      `shouldBe` [ [ IRNamedStruct (Identifier "Own") [] [NamedField (Identifier "s") (structTy lib "S" [u64]), NamedField (Identifier "o") (structTy lib "P" [])],
                     IRNamedStruct (Identifier "Wrap") [] [NamedField (Identifier "w") (TypeConstructor (LocalNameAccessChain (Identifier "Own")) [])]
                   ]
                 ]
    let script = irRoots !! 2
        chains = universeBi script :: [NameAccessChain]
    -- In the order of the module imports of post processing (sorted: the decimal address first)
    irRootImports script `shouldBe` [main, lib]
    -- No qualified chain is left; the casts, struct literals and their types name the roots
    [nac | nac@UnaliasedNameAccessChain {} <- chains] `shouldBe` []
    [t | t@(TypeConstructor (AliasedNameAccessChain r (Identifier "S")) _) <- universeBi script, r == lib] `shouldSatisfy` (not . null)
    [nac | nac@(AliasedNameAccessChain r (Identifier "Own")) <- chains, r == main] `shouldSatisfy` (not . null)
    [nac | nac@(AliasedNameAccessChain r (Identifier "P")) <- chains, r == lib] `shouldSatisfy` (not . null)
    -- The witnesses keep the bare struct names
    [nac | IntermediateTypeWithnessC nac _ <- universeBi script] `shouldSatisfy` all isLocal
    [ident | IntermediateTypeWithnessC (LocalNameAccessChain ident) _ <- universeBi script] `shouldSatisfy` (\is -> Identifier "S" `elem` is && Identifier "Own" `elem` is)

  it "Converts named and positional structs in the order of the module, without phantom flags and abilities" $ do
    -- The struct type parameters were renamed `tw_<snake>` by the type witness pass
    let moduleStr =
          "module NamedAddr::M { use OtherAddr::Other::{T}; struct A<phantom C, V: store> has key, store { x: V, y: u64 } "
            ++ "struct B<phantom C>(u64, T, A<C, u64>) has copy, drop; struct D has key { d: B<u64> } struct E(bool); }"
        otherStr = "module OtherAddr::Other { struct T has store { v: u64 } }"
        irRoots = convertSources [otherStr, moduleStr]
        tyLocal ident args = TypeConstructor (LocalNameAccessChain (Identifier ident)) args
        u64 = tyLocal "u64" []
    map irRootNamedStructs (drop 1 irRoots)
      `shouldBe` [ [ IRNamedStruct (Identifier "A") [Identifier "tw_c", Identifier "tw_v"] [NamedField (Identifier "x") (tyLocal "tw_v" []), NamedField (Identifier "y") u64],
                     IRNamedStruct (Identifier "D") [] [NamedField (Identifier "d") (tyLocal "B" [u64])]
                   ]
                 ]
    map irRootPositionalStructs (drop 1 irRoots)
      `shouldBe` [ [ IRPositionalStruct (Identifier "B") [Identifier "tw_c"] [u64, TypeConstructor (AliasedNameAccessChain (Identifier "module_42_other") (Identifier "T")) [], tyLocal "A" [tyLocal "tw_c" [], u64]],
                     IRPositionalStruct (Identifier "E") [] [tyLocal "bool" []]
                   ]
                 ]

  it "Calls global_IR and exists_IR with the address, the type witness and the state, also in a nested address" $ do
    let moduleStr = "module NamedAddr::M { struct R has key { owner: address } struct Q has key { v: u64 } }"
        scriptStr =
          "script { use NamedAddr::M; fun f(a: address) { abort 0 } spec f { "
            ++ "aborts_if exists<M::Q>(global<M::R>(a).owner); "
            ++ "ensures exists<M::Q>(global<M::R>(a).owner); "
            ++ "ensures global<M::R>(global<M::R>(a).owner) == global<M::R>(old(global<M::R>(a).owner)); } }"
        owner e = DotOrIndexChainExpr $ DotAccess e (Identifier "owner")
        -- `global_IR(address, R, state)`, under the downcast of the polymorphism pass
        globalR address state =
          CastingTerm $
            Casting
              (IntermediateExprExpr $ IntermediateAsData $ callExpr (local "global_IR") [address, witness "R", var state])
              (TypeConstructor (AliasedNameAccessChain (Identifier "module_0xab_m") (Identifier "R")) [])
        existsQ address state = callExpr (local "exists_IR") [address, witness "Q", var state]
    conditionsOf (convertSources [moduleStr, scriptStr])
      `shouldBe` [ UnaryOpExpr $ Negation $ existsQ (owner $ globalR (var "a") "s_i") "s_i",
                   existsQ (owner $ globalR (var "a") "s_f") "s_f",
                   -- `old` in the address changes the state of the address only
                   BinaryOpExprExpr $ Eq (globalR (owner $ globalR (var "a") "s_f") "s_f") (globalR (owner $ globalR (var "a") "s_i") "s_f")
                 ]

  it "Gives spec_now_seconds the state of its position (aborts_if, ensures, let, let post, old)" $ do
    let scriptStr =
          "script { use aptos_framework::timestamp; fun f(t: u64) { abort 0 } spec f { "
            ++ "let before = timestamp::spec_now_seconds(); let post after = timestamp::spec_now_seconds(); "
            ++ "let post start = old(timestamp::spec_now_seconds()); "
            ++ "aborts_if t >= timestamp::spec_now_seconds(); "
            ++ "ensures t < timestamp::spec_now_seconds(); "
            ++ "ensures old(timestamp::spec_now_seconds()) < timestamp::spec_now_seconds(); } }"
        irRoots = convertSources [scriptStr]
        now state = callExpr frameworkNow [var state]
    [(i, e) | IRSpecificationLet i e _ <- universeBi irRoots]
      `shouldBe` [(Identifier "before", now "s_i"), (Identifier "after", now "s_f"), (Identifier "start", now "s_i")]
    conditionsOf irRoots
      `shouldBe` [ UnaryOpExpr $ Negation $ CommaExpr [BinaryOpExprExpr $ Geq (var "t") (now "s_i")],
                   BinaryOpExprExpr $ Lt (var "t") (now "s_f"),
                   BinaryOpExprExpr $ Lt (now "s_i") (now "s_f")
                 ]

  it "Leaves unchanged a spec_now_seconds that is not the one of aptos_framework::timestamp, and address_of_IR" $ do
    -- Built by hand: the functions of the project's modules are removed before the conversion, so the preceding
    -- passes cannot resolve their calls. The callees are as left by post processing (qualified, or local)
    let callees =
          [ LocalNameAccessChain (Identifier "spec_now_seconds"),
            UnaliasedNameAccessChain (NumericalAddress $ LiteralIntHex "0xab") (Identifier "timestamp") (Identifier "spec_now_seconds"),
            UnaliasedNameAccessChain aptosFrameworkLibAddress (Identifier "other") (Identifier "spec_now_seconds"),
            UnaliasedNameAccessChain utilsLibAddress (Identifier "signer_utils") (Identifier "address_of_IR"),
            UnaliasedNameAccessChain aptosFrameworkLibAddress (Identifier "timestamp") (Identifier "spec_now_seconds")
          ]
        ensuresOf callee = SpecBlockMemberCondition $ SpecCondition {specConditionKind = SpecConditionEnsures, specConditionExpr = callExpr callee []}
        -- Puts the calls in the spec block of an annotated script
        withCalls b = b {specBlockMembers = map ensuresOf callees} :: SpecBlock
        root = transformBi withCalls $ annotateSpecBlocks $ parse $ scan "script { fun f() { abort 0 } spec f { ensures true; } }"
        aliased m i = AliasedNameAccessChain (Identifier m) (Identifier i)
    conditionsOf (convertSpecsToIR [root])
      `shouldBe` [ callExpr (local "spec_now_seconds") [],
                   callExpr (aliased "module_0xab_timestamp" "spec_now_seconds") [],
                   callExpr (aliased "module_aptos_framework_other" "spec_now_seconds") [],
                   callExpr (aliased "module_utils_signer_utils" "address_of_IR") [],
                   -- The framework one, as a control
                   callExpr frameworkNow [var "s_f"]
                 ]

  it "Keeps the lets in the order of the spec block, and the scripts in the order of the input" $ do
    let first = "script { fun first(a: u64) { abort 0 } spec first { let x = a; ensures x == a; let post y = x; let z = y; } }"
        second = "script { fun second() { abort 0 } spec second { ensures true; } }"
        irRoots = convertSpecsToIR $ runUpToPostProcessing $ map (parse . scan) [first, second]
    map (map specIRIdentifier . irRootSpecifications) irRoots `shouldBe` [[Identifier "first"], [Identifier "second"]]
    map specIRLetIdentifier (concatMap specIRLets $ concatMap irRootSpecifications irRoots) `shouldBe` map Identifier ["x", "y", "z"]

  it "Takes the type parameters from the target function, renamed, in order, without phantom flags and abilities" $ do
    let moduleStr = "module NamedAddr::M { struct R<phantom T> has key { v: u64 } }"
        scriptStr = "script { use NamedAddr::M; fun f<T: key + store, phantom CoinType>(a: address) { abort 0 } spec f { ensures exists<M::R<CoinType>>(a); } }"
        specs = concatMap irRootSpecifications $ convertSpecsToIR $ runUpToPostProcessing $ map (parse . scan) [moduleStr, scriptStr]
        typeParams = map Identifier ["tw_t", "tw_coin_type"]
    map specIRTypeParams specs `shouldBe` [typeParams]
    -- Each type parameter has its witness parameter, appended after the function parameters in the same order
    map specIRParameters specs
      `shouldBe` [ IRSpecificationParameter (Identifier "a", TypeConstructor (LocalNameAccessChain (Identifier "address")) [])
                     : [IRSpecificationParameter (tp, IntermediateTypeWitnessType) | tp <- typeParams]
                 ]

  it "Gives no type parameters to the spec of a non-generic function" $ do
    let specs = concatMap irRootSpecifications $ convertSpecsToIR $ runUpToPostProcessing [parse $ scan "script { fun f(a: u64) { abort 0 } spec f { ensures a == a; } }"]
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
        irRoots = convertSpecsToIR $ runUpToPostProcessing $ map (parse . scan) [moduleStr, scriptStr]
    map (map specIRIdentifier . irRootSpecifications) irRoots `shouldBe` [[], [Identifier "f"]]

  it "Skips the spec blocks of the modules, which may read `result`" $ do
    let moduleStr = "module NamedAddr::M { fun g(a: u64): u64 { abort 0 } spec g { ensures result == a; } }"
    map irRootSpecifications (convertSpecsToIR (runUpToPostProcessing [parse $ scan moduleStr])) `shouldBe` [[]]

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

  it "Converts the two modules and the four scripts of the Bet project, leaving no MSL node and no qualified chain" $ do
    (sourceFiles, addrAssoc) <- loadToml "test/Bet/Move.toml"

    let beforeIR = runUpToPostProcessingWith addrAssoc $ map snd sourceFiles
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

    let isScript (RScript _) = True
        isScript _ = False
        betRoot = Identifier "module_0xbe7_bet"
        scriptRoots = [r | (r, (_, root)) <- zip irRoots sourceFiles, isScript root]
    length irRoots `shouldBe` 6
    length scriptRoots `shouldBe` 4
    -- In the input order; the modules give no specification
    map irRootIdentifier irRoots `shouldMatchList` map Identifier ["module_0xbe7_bet", "module_0xc0_coinproxy", "script_0", "script_1", "script_2", "script_3"]
    [irRootIdentifier r | r <- irRoots, not (null $ irRootNamedStructs r)] `shouldMatchList` [betRoot]
    [map irNamedStructIdentifier (irRootNamedStructs r) | r <- irRoots, irRootIdentifier r == betRoot] `shouldSatisfy` all (\ss -> Identifier "Round" `elem` ss && Identifier "Bet" `elem` ss)
    concatMap irRootSpecifications [r | r <- irRoots, r `notElem` scriptRoots] `shouldBe` []
    -- Every script imports the Bet root, and the library modules the same way
    map irRootImports scriptRoots `shouldSatisfy` all (betRoot `elem`)
    concatMap irRootImports scriptRoots `shouldSatisfy` (Identifier "module_utils_coin_utils" `elem`)
    [nac | nac@UnaliasedNameAccessChain {} <- universeBi irRoots] `shouldBe` []
    map specIRIdentifier specs `shouldMatchList` map Identifier ["init_round", "join_round", "timeout_round", "win_round"]
    map specIRTypeParams specs `shouldBe` replicate 4 [Identifier "tw_coin_type"]
    map specIRStateIdentifiers specs `shouldBe` replicate 4 (stateParameter "s_i", stateParameter "s_f")
    length (concatMap specIRConditions specs) `shouldBe` length keptConditions
    filter isMslNode (universeBi specs) `shouldBe` []
    Identifier "global_IR" `elem` calledNames `shouldBe` True
    Identifier "exists_IR" `elem` calledNames `shouldBe` True

  it "Gives every spec_now_seconds call of the Bet project its state: s_i in the aborts_if, s_f in the ensures" $ do
    (sourceFiles, addrAssoc) <- loadToml "test/Bet/Move.toml"
    let irRoots = convertSpecsToIR $ runUpToPostProcessingWith addrAssoc $ map snd sourceFiles
        timeoutRound = [s | s@IRSpecification {specIRIdentifier = Identifier "timeout_round"} <- universeBi irRoots]
        -- The arguments of every call of a function named `spec_now_seconds`, whatever its qualification
        nowArguments e = [pseofcFields | PositionalStructExprOrFunctionCall {pseofcNameAccessChain, pseofcFields} <- universeBi e, Identifier "spec_now_seconds" `elem` universeBi pseofcNameAccessChain]
        conditions = [c | IRSpecificationCondition c <- concatMap specIRConditions timeoutRound]
        -- In timeout_round the calls are under a comparison: `>=` in the (negated) `aborts_if`, `<` in the `ensures`
        (abortsIf, ensures) = ([c | c@(UnaryOpExpr (Negation _)) <- conditions], [c | c@(BinaryOpExprExpr (Lt _ _)) <- conditions])
    length timeoutRound `shouldBe` 1
    concatMap nowArguments abortsIf `shouldBe` [[var "s_i"]]
    concatMap nowArguments ensures `shouldBe` [[var "s_f"]]
    -- These two are all the calls of the project: none is left without a state
    nowArguments irRoots `shouldMatchList` [[var "s_i"], [var "s_f"]]

  where
    -- Checks if a chain is a local name
    isLocal (LocalNameAccessChain _) = True
    isLocal _ = False

    -- The conditions of all the specifications, in order, as plain expressions.
    -- Used to compare them with hand-built ones
    conditionsOf irRoots = [c | IRSpecificationCondition c <- concatMap specIRConditions $ concatMap irRootSpecifications irRoots]

    -- A local name, and the expression reading the variable of that name.
    -- `var` builds the states `s_i` / `s_f` too
    local = LocalNameAccessChain . Identifier
    var = NameAccessChainExpr . local

    -- The type witness argument of a struct without type parameters, given its bare name.
    -- It is the second argument of `global_IR` / `exists_IR`
    witness ident = IntermediateExprExpr $ IntermediateTypeWitnessExprExpr $ IntermediateTypeWithnessC (local ident) []

    -- The call of a function without type arguments, given its callee and its arguments.
    -- Any chain is accepted as callee
    callExpr callee args =
      PositionalStructExprOrFunctionCallExpr
        PositionalStructExprOrFunctionCall {pseofcNameAccessChain = callee, pseofcTypeArgs = [], pseofcFields = args}

    -- The callee of the framework's `spec_now_seconds` in the IR.
    -- Written out, to check the module identifier built by the conversion
    frameworkNow = AliasedNameAccessChain (Identifier "module_aptos_framework_timestamp") (Identifier "spec_now_seconds")

spec :: Spec
spec = testConvertSpecsToIR
