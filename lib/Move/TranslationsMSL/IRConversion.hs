module Move.TranslationsMSL.IRConversion (convertSpecsToIR) where

import Data.Generics.Uniplate.Data (descend, transformBi, universeBi)
import Data.List (find, mapAccumL)
import Data.Maybe (mapMaybe)
import IRSpecificationLang.IR_AST
import Move.AST
import Move.Translations.Utils (aptosFrameworkLibAddress, parenthesiseCompound, stringifyAddress)

-- |
-- MSL pass (doc/msl.md, step 6) converting the roots into the IR specification language (`IR_AST`), the last pass
-- before validator generation. To be run after `postProcessRootsMSL`: no `==>`, schema or MSL built-in call is left,
-- `global` / `exists` / `old` being the nodes `IntermediateMSLGlobal`, `IntermediateExists`, `IntermediateMSLOld`,
-- every imported name is fully qualified and every `use` is a module import.
--
-- Every script and module is converted, in the order of the input (user, 2026-12-14), into one `IRRoot` (see
-- `convertRoot`): a script is named `script_<i>` (`i` counting the scripts only, from 0) and holds one
-- `IRSpecification` per function spec block (see `convertSpecBlock`), whose expressions are compiled with the two
-- state parameters of the PhD notes (see `compileExpr`); a module is named `module_<address>_<module>` and holds its
-- structs, its spec blocks being skipped. No scope and no UUID are needed
convertSpecsToIR :: [Root] -> [IRRoot]
convertSpecsToIR roots = snd $ mapAccumL convert 0 roots
  where
    -- Converts a root, counting the scripts converted so far
    convert :: Int -> Root -> (Int, IRRoot)
    convert scriptIndex root@(RScript _) = (scriptIndex + 1, convertRoot (Identifier $ "script_" ++ show scriptIndex) root)
    convert scriptIndex root@(RModule Module {moduleAddress, moduleIdentifier}) =
      (scriptIndex, convertRoot (moduleRootIdentifier moduleAddress moduleIdentifier) root)

-- |
-- The identifier of the IR root of a module: `module_<address>_<module>`, the address stringified by
-- `stringifyAddress` (e.g. `module_0xbe7_bet`, `module_utils_coin_utils`)
moduleRootIdentifier :: Address -> Identifier -> Identifier
moduleRootIdentifier address (Identifier moduleIdent) = Identifier $ "module_" ++ stringifyAddress address ++ "_" ++ moduleIdent

-- |
-- Converts a root, given its identifier. Every qualified chain `A::m::x` becomes
-- `module_A_m.x` (`AliasedNameAccessChain`), in expressions and types alike; local names and the (bare) type witnesses
-- are unchanged. Every module import becomes an import of `module_A_m`, library modules included. A script
-- gives its specifications, a module its named and positional structs (in its order; its spec blocks are skipped)
convertRoot :: Identifier -> Root -> IRRoot
convertRoot identifier root =
  IRRoot
    { irRootIdentifier = identifier,
      irRootImports = [moduleRootIdentifier useAddress useIdentifier | TopLevelUse Use {useAddress, useIdentifier} <- topLevels],
      irRootNamedStructs = if isModule then mapMaybe convertNamedStruct topLevels else [],
      irRootPositionalStructs = if isModule then mapMaybe convertPositionalStruct topLevels else [],
      irRootSpecifications = if isModule then [] else mapMaybe convertSpecTopLevel topLevels
    }
  where
    (isModule, topLevels) = case transformBi qualifiedToRoot root of
      RModule Module {moduleTopLevels} -> (True, moduleTopLevels)
      RScript Script {scriptTopLevels} -> (False, scriptTopLevels)

    -- Rewrites a qualified chain into a name of the root declaring it
    qualifiedToRoot :: NameAccessChain -> NameAccessChain
    qualifiedToRoot (UnaliasedNameAccessChain address moduleIdent ident) = AliasedNameAccessChain (moduleRootIdentifier address moduleIdent) ident
    qualifiedToRoot nac = nac

    -- Converts a spec block, and skips every other top level
    convertSpecTopLevel (TopLevelSpecBlock specBlock) = Just $ convertSpecBlock specBlock
    convertSpecTopLevel _ = Nothing

    -- Converts a named struct, and skips every other top level
    convertNamedStruct (TopLevelNamedStruct NamedStruct {namedStructIdentifier, namedStructTypeParameters, namedStructFields}) =
      Just $ IRNamedStruct namedStructIdentifier (map typeIdentifier namedStructTypeParameters) namedStructFields
    convertNamedStruct _ = Nothing

    -- Converts a positional struct (its fields are just their types), and skips every other top level
    convertPositionalStruct (TopLevelPositionalStruct PositionalStruct {positionalStructIdentifier, positionalStructTypeParameters, positionalStructFields}) =
      Just $ IRPositionalStruct positionalStructIdentifier (map typeIdentifier positionalStructTypeParameters) [t | PositionalField t <- positionalStructFields]
    convertPositionalStruct _ = Nothing

-- | The reserved identifier of the initial state parameter of the IR specifications
initialStateIdentifier :: Identifier
initialStateIdentifier = Identifier "s_i"

-- | The reserved identifier of the final state parameter of the IR specifications
finalStateIdentifier :: Identifier
finalStateIdentifier = Identifier "s_f"

-- |
-- The reserved identifiers, which the MSL code of a converted spec block may neither bind nor read: the two states,
-- and `result` (the return value of the target function, not supported: user, 2026-12-11)
reservedIdentifiers :: [Identifier]
reservedIdentifiers = [initialStateIdentifier, finalStateIdentifier, Identifier "result"]

-- |
-- The names of the IR state primitives (`global_IR`, `exists_IR`), called with the address, the type witness and the
-- state, in this order (user, 2026-12-15; D10 of the PhD notes has the state first)
stateCallIdentifiers :: (Identifier, Identifier)
stateCallIdentifiers = (Identifier "global_IR", Identifier "exists_IR")

-- |
-- The callee of `aptos_framework::timestamp::spec_now_seconds`, as rewritten by `convertRoot`: the only library
-- function given a state argument, since it reads the global state (user, 2026-12-15)
specNowSecondsCallee :: NameAccessChain
specNowSecondsCallee =
  AliasedNameAccessChain (moduleRootIdentifier aptosFrameworkLibAddress (Identifier "timestamp")) (Identifier "spec_now_seconds")

-- |
-- Converts a function spec block into an `IRSpecification`:
--
-- * the identifier is the target function's name, the type parameters the identifiers of the type parameters of its
--   `SpecBTFAnnotations` (copied from the function definition by `annotateSpecBlocks`, already renamed `tw_<snake>`
--   by `translateTParamsInSpecs`, in the definition's order; phantom flags and abilities dropped), the parameters
--   those of its `SpecBTFAnnotations` (witnesses included, UUIDs dropped), and the states the reserved `s_i`, `s_f`
--   of type `IntermediateTypeState`;
-- * the lets keep their order: `let x = e` is compiled with `(s_i, s_i)`, `let post x = e` with `(s_i, s_f)`;
-- * the conditions keep their order: `ensures e` becomes `⟦e⟧(s_i, s_f)`, `aborts_if e` becomes `!⟦e⟧(s_i, s_i)`,
--   and `modifies` is dropped (it does not occur in the IR).
--
-- The lets go in their own list, before every condition, which changes the meaning only if a let shadows a name read
-- by an earlier condition (accepted, user 2026-12-11). A schema block, an unannotated spec, an `include`, a spec
-- variable, or a reserved name (`s_i`, `s_f`, `result`, see `reservedIdentifiers`) bound by a parameter or a let, or
-- read by any member (`modifies` included), is an error
convertSpecBlock :: SpecBlock -> IRSpecification
convertSpecBlock SpecBlock {specBlockTarget, specBlockMembers} = case specBlockTarget of
  SpecBlockTargetSchema schemaIdent _ ->
    error $ "Spec schema found by `convertSpecsToIR` (run `inlineSpecSchemas` first): " ++ show schemaIdent
  SpecBlockTargetFunction targetIdent Nothing ->
    error $ "Spec block target function not annotated (run `annotateSpecBlocks` first): " ++ show targetIdent
  SpecBlockTargetFunction targetIdent (Just SpecBTFAnnotations {sbtpFunctionTypeParameters, sbtfFunctionParameters})
    | Just member <- find isUnsupported specBlockMembers ->
        error $ "Unsupported member of the spec block of " ++ show targetIdent ++ " found by `convertSpecsToIR`: " ++ show member
    | Just reserved <- find (`elem` reservedIdentifiers) boundIdentifiers ->
        error $ "The spec block of " ++ show targetIdent ++ " binds a reserved name: " ++ show reserved
    | Just reserved <- find (`elem` reservedIdentifiers) readIdentifiers ->
        error $ "The spec block of " ++ show targetIdent ++ " reads a reserved name: " ++ show reserved
    | otherwise ->
        IRSpecification
          { specIRIdentifier = targetIdent,
            specIRTypeParams = map typeIdentifier sbtpFunctionTypeParameters,
            specIRParameters = [IRSpecificationParameter (parameterIdentifier, parameterType) | Parameter {parameterIdentifier, parameterType} <- sbtfFunctionParameters],
            specIRStateIdentifiers = (stateParameter initialStateIdentifier, stateParameter finalStateIdentifier),
            specIRLets = map convertLet specLets,
            specIRConditions = mapMaybe convertCondition [condition | SpecBlockMemberCondition condition <- specBlockMembers]
          }
    where
      specLets = [specLet | SpecBlockMemberLet specLet <- specBlockMembers]
      boundIdentifiers = map parameterIdentifier sbtfFunctionParameters ++ map specLetIdentifier specLets
      -- The variables read by the members (a struct field or a function named so is not a variable)
      readIdentifiers = [ident | NameAccessChainExpr (LocalNameAccessChain ident) <- universeBi specBlockMembers]
  where
    -- Members left by the previous passes that the IR conversion does not support
    isUnsupported (SpecBlockMemberInclude _) = True
    isUnsupported (SpecBlockMemberVariable _) = True
    isUnsupported _ = False

    stateParameter ident = IRSpecificationParameter (ident, IntermediateTypeState)

-- | Compiles a spec `let` (`let`: pre-state, `let post`: post-state); its type is not inferred yet
convertLet :: SpecLet -> IRSpecificationLet
convertLet SpecLet {specLetIsPost, specLetIdentifier, specLetExpr} =
  IRSpecificationLet
    { specIRLetIdentifier = specLetIdentifier,
      specIRLetExpr = compileExpr (initialStateIdentifier, if specLetIsPost then finalStateIdentifier else initialStateIdentifier) specLetExpr,
      specIRLetType = Nothing
    }

-- |
-- Compiles a spec condition: `ensures e` with `(s_i, s_f)`, `aborts_if e` negated and with `(s_i, s_i)`
-- (parenthesised by `parenthesiseCompound`, since the Aiken generator adds no parentheses); `modifies` gives `Nothing`
convertCondition :: SpecCondition -> Maybe IRSpecificationCondition
convertCondition SpecCondition {specConditionKind, specConditionExpr} = case specConditionKind of
  SpecConditionEnsures -> Just $ IRSpecificationCondition $ compileExpr (initialStateIdentifier, finalStateIdentifier) specConditionExpr
  SpecConditionAbortsIf ->
    Just $ IRSpecificationCondition $ UnaryOpExpr $ Negation $ parenthesiseCompound $ compileExpr (initialStateIdentifier, initialStateIdentifier) specConditionExpr
  SpecConditionModifies -> Nothing

-- |
-- Compiles an expression with the state parameters `(s1, s2)`, the names of the variables holding the states:
--
-- * `old(e)` (`IntermediateMSLOld`) becomes `⟦e⟧(s1, s1)`, parenthesised by `parenthesiseCompound`, since `old`
--   delimited it; its type is dropped;
-- * `global<T>(a, tw)` (`IntermediateMSLGlobal`) becomes `global_IR(⟦a⟧(s1, s2), tw, s2)`, and `exists` likewise
--   `exists_IR`; `T` is dropped (the cast `as_data(..) as T` of the polymorphism pass stays around the call);
-- * `spec_now_seconds()` of `aptos_framework::timestamp` (`specNowSecondsCallee`) becomes `spec_now_seconds(s2)`; no
--   other function gets a state, not even one with the same name in another module;
-- * every other expression is kept, with its sub-expressions compiled with the same states (`descend`)
compileExpr :: (Identifier, Identifier) -> Expr -> Expr
compileExpr (s1, _) (IntermediateExprExpr (IntermediateMSLOld e _)) = parenthesiseCompound $ compileExpr (s1, s1) e
compileExpr states@(_, s2) (IntermediateExprExpr (IntermediateMSLGlobal address _ tw)) =
  stateCall (fst stateCallIdentifiers) (compileExpr states address) tw s2
compileExpr states@(_, s2) (IntermediateExprExpr (IntermediateExists address _ tw)) =
  stateCall (snd stateCallIdentifiers) (compileExpr states address) tw s2
compileExpr states@(_, s2) (PositionalStructExprOrFunctionCallExpr call@PositionalStructExprOrFunctionCall {pseofcNameAccessChain, pseofcFields})
  | pseofcNameAccessChain == specNowSecondsCallee =
      PositionalStructExprOrFunctionCallExpr call {pseofcFields = map (compileExpr states) pseofcFields ++ [stateArgument s2]}
compileExpr states expr = descend (compileExpr states) expr

-- | Builds the call of an IR state primitive: `name(address, tw, state)`
stateCall :: Identifier -> Expr -> IntermediateTypeWitnessExpr -> Identifier -> Expr
stateCall name address tw state =
  PositionalStructExprOrFunctionCallExpr
    PositionalStructExprOrFunctionCall
      { pseofcNameAccessChain = LocalNameAccessChain name,
        pseofcTypeArgs = [],
        pseofcFields = [address, IntermediateExprExpr $ IntermediateTypeWitnessExprExpr tw, stateArgument state]
      }

-- |
-- The argument passing a state to a call: the variable holding it (`s_i` or `s_f`), given its name. Shared by the
-- state primitives and `spec_now_seconds`
stateArgument :: Identifier -> Expr
stateArgument = NameAccessChainExpr . LocalNameAccessChain
