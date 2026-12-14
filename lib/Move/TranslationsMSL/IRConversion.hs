module Move.TranslationsMSL.IRConversion (convertSpecsToIR) where

import Data.Generics.Uniplate.Data (descend, universeBi)
import Data.List (find)
import Data.Maybe (mapMaybe)
import IRSpecificationLang.IR_AST
import Move.AST
import Move.Translations.Utils (parenthesiseCompound)

-- |
-- MSL pass (doc/msl.md, step 6) converting the spec blocks into the IR specification language (`IR_AST`), the last
-- pass before validator generation. To be run after `postProcessRootsMSL`: no `==>`, schema or MSL built-in call is
-- left, `global` / `exists` / `old` being the nodes `IntermediateMSLGlobal`, `IntermediateExists`, `IntermediateMSLOld`.
--
-- Only the scripts are converted (user, 2026-12-11), one `IRRoot` each, in the order of the input, named with the
-- placeholder `script_<i>` (`i` counting the scripts from 0; user, 2026-12-14), with no import and no struct
-- declaration yet (to do, doc/msl.md): Move modules,
-- `CoinProxy` included, are skipped, as are every top level other than a spec block (uses, structs, constants).
-- Each function spec block of a script becomes one `IRSpecification` (see `convertSpecBlock`), whose expressions are
-- compiled with the two state parameters of the PhD notes (see `compileExpr`). No scope and no UUID are needed
convertSpecsToIR :: [Root] -> [IRRoot]
convertSpecsToIR roots =
  [ IRRoot
      { irRootIdentifier = Identifier $ "script_" ++ show index,
        -- To do (doc/msl.md): the imports of the post-processed script and the struct declarations of the modules
        irRootImports = [],
        irRootNamedStructs = [],
        irRootSpecifications = mapMaybe convertTopLevel scriptTopLevels
      }
    | (index, Script {scriptTopLevels}) <- zip [0 :: Int ..] [script | RScript script <- roots]
  ]
  where
    -- Converts a spec block, and skips every other top level
    convertTopLevel (TopLevelSpecBlock specBlock) = Just $ convertSpecBlock specBlock
    convertTopLevel _ = Nothing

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
-- The names of the IR state primitives (`global_IR`, `exists_IR`), called with the state, the type witness and the
-- address, in this order (D10 of the PhD notes)
stateCallIdentifiers :: (Identifier, Identifier)
stateCallIdentifiers = (Identifier "global_IR", Identifier "exists_IR")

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
-- * `global<T>(a, tw)` (`IntermediateMSLGlobal`) becomes `global_IR(s2, tw, ⟦a⟧(s1, s2))`, and `exists` likewise
--   `exists_IR`; `T` is dropped (the cast `as_data(..) as T` of the polymorphism pass stays around the call);
-- * every other expression is kept, with its sub-expressions compiled with the same states (`descend`)
compileExpr :: (Identifier, Identifier) -> Expr -> Expr
compileExpr (s1, _) (IntermediateExprExpr (IntermediateMSLOld e _)) = parenthesiseCompound $ compileExpr (s1, s1) e
compileExpr states@(_, s2) (IntermediateExprExpr (IntermediateMSLGlobal address _ tw)) =
  stateCall (fst stateCallIdentifiers) s2 tw (compileExpr states address)
compileExpr states@(_, s2) (IntermediateExprExpr (IntermediateExists address _ tw)) =
  stateCall (snd stateCallIdentifiers) s2 tw (compileExpr states address)
compileExpr states expr = descend (compileExpr states) expr

-- | Builds the call of an IR state primitive: `name(state, tw, address)`
stateCall :: Identifier -> Identifier -> IntermediateTypeWitnessExpr -> Expr -> Expr
stateCall name state tw address =
  PositionalStructExprOrFunctionCallExpr
    PositionalStructExprOrFunctionCall
      { pseofcNameAccessChain = LocalNameAccessChain name,
        pseofcTypeArgs = [],
        pseofcFields = [NameAccessChainExpr $ LocalNameAccessChain state, IntermediateExprExpr $ IntermediateTypeWitnessExprExpr tw, address]
      }
