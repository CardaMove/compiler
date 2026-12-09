module Move.TranslationsMSL.MSLUtils (rewriteMSLBuiltinsAsIR) where

import Control.Monad.State (evalState)
import Move.AST
import Move.Translations.TraversalUtils (TraversalMapper, traversalIdentity, traverseRootPostOrderMSL)
import Move.Translations.Utils
  ( VariableAnnotations (VariableAnnotations),
    booleanType,
    getNacFromScopes,
    inferExprType,
    iterateWithOthers,
    mslExistsBuiltinUUID,
    mslGlobalBuiltinUUID,
    mslOldBuiltinUUID,
    mslPublishBuiltinUUID,
    mslRemoveBuiltinUUID,
  )

-- |
-- MSL pass (doc/msl.md, step 6) rewriting the calls of the MSL built-ins inside the spec blocks as intermediate nodes.
-- To be run after `translateTParamsInSpecs` (the built-ins with a type argument must have their type witness argument,
-- appended last) and before the MSL polymorphism pass:
--
-- * `global<T>(a, tw)` becomes `IntermediateMSLGlobal a T tw`;
-- * `exists<T>(a, tw)` becomes `IntermediateExists a T tw` (the node of the Move runtime mode);
-- * `old(e)` becomes `IntermediateMSLOld e τ`, with `τ` the type of `e` (`inferExprType`); it has no witness;
-- * `publish<T>(a, v, tw)` is desugared into `old(!exists<T>(a, tw)) && global<T>(a, tw) == v`;
-- * `remove<T>(a, tw)` is desugared into `old(exists<T>(a, tw)) && !exists<T>(a, tw)`.
--
-- The desugarings duplicate `a` and `tw`. The calls are resolved through the scope (`traverseRootPostOrderMSL`), by the
-- UUID of the built-in in `mslStdLibScope`, so a function with the same name is never captured. The traversal is
-- post-order, so inner calls are rewritten first and `inferExprType` sees the already rewritten sub-expressions.
-- The conditions of every kind are rewritten, `modifies` included (`modifies global<T>(a)` becomes `modifies` of an
-- `IntermediateMSLGlobal`), to keep the representation uniform; the polymorphism pass is expected to add no cast there.
--
-- A malformed call (not exactly one type argument, missing witness, wrong number of arguments) is an error.
-- Spec schemas must have been inlined already: a schema block is an error, as is a function spec block without
-- `SpecBTFAnnotations`. No UUID is created, so the pass is a plain function on the roots (as `inlineSpecSchemas`),
-- with no `State Int` counter
rewriteMSLBuiltinsAsIR :: [Root] -> [Root]
rewriteMSLBuiltinsAsIR roots = evalState (iterateWithOthers rootIterator (map checkRoot roots)) ()
  where
    -- Rewrites the calls of a root, resolving them with the MSL library and the other roots
    rootIterator root otherRoots = return $ fst $ traverseRootPostOrderMSL rewriteBuiltinCall traversalIdentity traversalIdentity root () otherRoots

-- |
-- Checks that every spec block of a root is an annotated function spec block, raising an error (when the top level is
-- evaluated) on a spec schema or on a function spec block without `SpecBTFAnnotations`
checkRoot :: Root -> Root
checkRoot (RModule rModule@Module {moduleTopLevels}) = RModule rModule {moduleTopLevels = map checkTopLevel moduleTopLevels}
checkRoot (RScript rScript@Script {scriptTopLevels}) = RScript rScript {scriptTopLevels = map checkTopLevel scriptTopLevels}

-- |
-- Returns the top level unchanged, unless it is a spec schema or a function spec block without `SpecBTFAnnotations`,
-- which are errors (schemas are inlined by `inlineSpecSchemas`, annotations filled by `annotateSpecBlocks`)
checkTopLevel :: TopLevel -> TopLevel
checkTopLevel (TopLevelSpecBlock SpecBlock {specBlockTarget = SpecBlockTargetSchema schemaIdent _}) =
  error $ "Spec schema found by `rewriteMSLBuiltinsAsIR` (run `inlineSpecSchemas` first): " ++ show schemaIdent
checkTopLevel (TopLevelSpecBlock SpecBlock {specBlockTarget = SpecBlockTargetFunction targetIdent Nothing}) =
  error $ "Spec block target function not annotated (run `annotateSpecBlocks` first): " ++ show targetIdent
checkTopLevel topLevel = topLevel

-- |
-- Expression mapper of `rewriteMSLBuiltinsAsIR`: rewrites a call of an MSL built-in (recognised by the UUID of the
-- callee in the scope) as its intermediate node or desugaring, and leaves every other expression unchanged
rewriteBuiltinCall :: TraversalMapper Expr ()
rewriteBuiltinCall expr@(PositionalStructExprOrFunctionCallExpr call@PositionalStructExprOrFunctionCall {pseofcNameAccessChain, pseofcTypeArgs, pseofcFields}) scopes state =
  case getNacFromScopes pseofcNameAccessChain scopes of
    VariableAnnotations (Just uuid) _
      | uuid == mslGlobalBuiltinUUID ->
          let (t, address, w) = singleArgument "global" call
           in (global address t w, state)
      | uuid == mslExistsBuiltinUUID ->
          let (t, address, w) = singleArgument "exists" call
           in (exists address t w, state)
      | uuid == mslPublishBuiltinUUID -> case builtinArguments "publish" 2 call of
          (t, [address, value], w) ->
            (andExpr (old (notExpr $ exists address t w) booleanType) (BinaryOpExprExpr $ Eq (global address t w) value), state)
          _ -> error $ "Unreachable: wrong number of arguments of `publish` after the check: " ++ show call
      | uuid == mslRemoveBuiltinUUID ->
          let (t, address, w) = singleArgument "remove" call
           in (andExpr (old (exists address t w) booleanType) (notExpr $ exists address t w), state)
      | uuid == mslOldBuiltinUUID -> case (pseofcTypeArgs, pseofcFields) of
          ([], [oldExpr]) -> (old oldExpr (inferExprType oldExpr scopes), state)
          _ -> error $ "Found a call of the MSL built-in `old` with invalid arguments (expected no type arguments and one argument): " ++ show call
    _ -> (expr, state)
  where
    global address t w = IntermediateExprExpr $ IntermediateMSLGlobal address t w
    exists address t w = IntermediateExprExpr $ IntermediateExists address t w
    old e t = IntermediateExprExpr $ IntermediateMSLOld e t
    notExpr = UnaryOpExpr . Negation
    andExpr l r = BinaryOpExprExpr $ And l r
rewriteBuiltinCall expr _ state = (expr, state)

-- |
-- Same as `builtinArguments`, for a built-in taking only an address (`global`, `exists`, `remove`):
-- returns its type argument, its address argument and its type witness
singleArgument :: String -> PositionalStructExprOrFunctionCall -> (Type, Expr, IntermediateTypeWitnessExpr)
singleArgument name call = case builtinArguments name 1 call of
  (t, [address], w) -> (t, address, w)
  _ -> error $ "Unreachable: wrong number of arguments of `" ++ name ++ "` after the check: " ++ show call

-- |
-- Splits the call of an MSL built-in with one type parameter into its type argument, its `arity` arguments and the
-- type witness appended last by `translateTParamsInSpecs`. A different number of type arguments or of arguments,
-- or a last argument that is not a type witness, is an error
builtinArguments :: String -> Int -> PositionalStructExprOrFunctionCall -> (Type, [Expr], IntermediateTypeWitnessExpr)
builtinArguments name arity call@PositionalStructExprOrFunctionCall {pseofcTypeArgs, pseofcFields} = case pseofcTypeArgs of
  [t]
    | length pseofcFields == arity + 1,
      IntermediateExprExpr (IntermediateTypeWitnessExprExpr w) <- last pseofcFields ->
        (t, init pseofcFields, w)
    | otherwise ->
        error $
          "Found a call of the MSL built-in `" ++ name ++ "` with invalid arguments (expected " ++ show arity ++ " followed by the type witness; run `translateTParamsInSpecs` first): " ++ show call
  _ -> error $ "Found a call of the MSL built-in `" ++ name ++ "` with invalid type arguments (expected exactly one): " ++ show call
