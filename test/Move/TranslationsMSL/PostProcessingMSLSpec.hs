module Move.TranslationsMSL.PostProcessingMSLSpec (spec) where

import Control.Exception (ErrorCall (ErrorCall), evaluate)
import Control.Monad.State (evalState, runState)
import Data.Char (isUpper)
import Data.Generics.Uniplate.Data (universeBi)
import Data.List (isPrefixOf)
import qualified Data.Map as Map
import IRSpecificationLang.IR_AST (IRRoot)
import Move.AST
import Move.Lexer (scan)
import Move.Loader.Loader (AddrAssociations, loadToml)
import Move.Parser (parse)
import Move.Translations.Utils (annotateBindingsWithUUID, aptosFrameworkLibAddress, stdLibAddress, utilsLibAddress)
import Move.TranslationsMSL.IRConversion (convertSpecsToIR)
import Move.TranslationsMSL.Implications (rewriteImplications)
import Move.TranslationsMSL.MSLUtils (rewriteMSLBuiltinsAsIR)
import Move.TranslationsMSL.PolymorphismMSL (translatePolymorphismInSpecs)
import Move.TranslationsMSL.PostProcessingMSL (mslUtilsUses, postProcessRootsMSL)
import Move.TranslationsMSL.PreProcessingMSL (annotateSpecBlocks, stripMoveFunctions)
import Move.TranslationsMSL.SpecInlining (inlineSpecSchemas)
import Move.TranslationsMSL.TypeWitnessMSL (translateTParamsInSpecs)
import Test.Hspec

-- |
-- Parses the given fixture file of this module (one root)
parseFixture :: Int -> IO Root
parseFixture n = parse . scan <$> readFile ("test/Move/TranslationsMSL/files/PostProcessingMSLSpec_" ++ show n ++ ".move")

-- |
-- Runs the MSL passes preceding `postProcessRootsMSL` (as `mslTranspiler` does), up to `rewriteImplications`
runUpToImplications :: [Root] -> [Root]
runUpToImplications roots =
  let (annotated, uuid) = runState (mapM annotateBindingsWithUUID $ inlineSpecSchemas $ stripMoveFunctions $ map annotateSpecBlocks roots) 0
   in rewriteImplications $ translatePolymorphismInSpecs $ rewriteMSLBuiltinsAsIR $ evalState (translateTParamsInSpecs annotated) uuid

-- | The address table of the fixtures: a hex address (to check the lowercasing) and a decimal one
fixtureAddresses :: AddrAssociations
fixtureAddresses = Map.fromList [(Identifier "NamedAddr", LiteralIntHex "0xAB"), (Identifier "OtherAddr", LiteralIntDec 42)]

-- |
-- Checks that the given error is an `ErrorCall` whose message starts with the given prefix
errorStartingWith :: String -> ErrorCall -> Bool
errorStartingWith prefix (ErrorCall msg) = prefix `isPrefixOf` msg

-- | The uses at the top level of a root
rootUses :: Root -> [Use]
rootUses root = [u | TopLevelUse u <- universeBi root]

-- | The chains of the type witnesses of the given roots
witnessChains :: [Root] -> [NameAccessChain]
witnessChains roots = [nac | IntermediateTypeWithnessC nac _ <- universeBi roots]

-- | The last identifier of a chain
chainName :: NameAccessChain -> Identifier
chainName (LocalNameAccessChain ident) = ident
chainName (AliasedNameAccessChain _ ident) = ident
chainName (UnaliasedNameAccessChain _ _ ident) = ident

testPostProcessRootsMSL :: Spec
testPostProcessRootsMSL = describe "Tests the function `postProcessRootsMSL`" $ do
  it "Qualifies the names, maps the library names, resolves and lowercases addresses, reduces witnesses, regenerates imports" $ do
    roots <- mapM parseFixture [0 .. 3]
    expectedStr <- readFile "test/Move/TranslationsMSL/files/PostProcessingMSLSpec_4.txt"

    -- Module `Main`: member import (`S`), aliased module (`L::W`), module import (`Other::T`), `Self::Own` and the own
    -- `Own` local, field types qualified; `address_of` -> `utils::signer_utils::address_of_IR`, `coin::X` ->
    -- `utils::coin_utils::X`, `timestamp::*` untouched; `@NamedAddr` -> `@0xab`; variables and primitive types
    -- unchanged; witnesses bare (`Coin`, `W<Own>`, ...); the user uses replaced by the fixed utils imports and one
    -- module import per referenced module (`lib` once). Script: own constant `C` local, `signer::address_of` mapped,
    -- `Own` from `main`, an explicit `OtherAddr::Other::T`
    drop 2 (postProcessRootsMSL fixtureAddresses (runUpToImplications roots)) `shouldBe` read expectedStr

  it "Excludes the root's own module from the imports, even when referred to with a qualified name" $ do
    let moduleStr = "module NamedAddr::M { struct R has key { v: u64 } fun f(a: address) { abort 0 } spec f { ensures exists<NamedAddr::M::R>(a); } }"
        results = postProcessRootsMSL fixtureAddresses $ runUpToImplications [parse $ scan moduleStr]
    length results `shouldBe` 1
    concatMap rootUses results `shouldBe` mslUtilsUses
    [nac | nac <- universeBi results, chainName nac == Identifier "R"] `shouldBe` [LocalNameAccessChain (Identifier "R"), LocalNameAccessChain (Identifier "R")]

  it "Fails on a named address missing from the address table" $ do
    let scriptStr = "script { fun f() { abort 0 } spec f { ensures @Unknown == @Unknown; } }"
    evaluate (length $ show $ postProcessRootsMSL fixtureAddresses $ runUpToImplications [parse $ scan scriptStr])
      `shouldThrow` errorStartingWith "Unresolved named address"

  it "Post-processes Bet: no project named address, only generated uses, bare witnesses, no std::signer chain" $ do
    (files, addrAssoc) <- loadToml "test/Bet/Move.toml"
    let result = postProcessRootsMSL addrAssoc $ runUpToImplications $ map snd files
        keptAddresses = [utilsLibAddress, stdLibAddress, aptosFrameworkLibAddress]
    length result `shouldBe` length files
    [a | a@(NamedAddress _) <- universeBi result, a `notElem` keptAddresses] `shouldBe` []
    -- Every root starts with the fixed utils imports; the other uses are member-less module imports
    mapM_ (\root -> take 2 (rootUses root) `shouldBe` mslUtilsUses) result
    [u | root <- result, u@Use {useMembers} <- drop 2 (rootUses root), not (null useMembers)] `shouldBe` []
    -- Module identifiers lowercased, in declarations and chains
    [ident | Module {moduleIdentifier = Identifier ident} <- universeBi result, any isUpper ident] `shouldBe` []
    [m | UnaliasedNameAccessChain _ (Identifier m) _ <- universeBi result, any isUpper m] `shouldBe` []
    witnessChains result `shouldSatisfy` (not . null)
    [nac | nac <- witnessChains result, not (isLocal nac)] `shouldBe` []
    [nac | nac@(UnaliasedNameAccessChain address (Identifier "signer") _) <- universeBi result, address == stdLibAddress] `shouldBe` []
    -- The conversion to IR still runs on the result
    length (convertSpecsToIR result :: [IRRoot]) `shouldBe` 4
  where
    -- Checks if a chain is a local name
    isLocal (LocalNameAccessChain _) = True
    isLocal _ = False

spec :: Spec
spec = do
  testPostProcessRootsMSL
