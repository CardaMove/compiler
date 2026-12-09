module Move.TranslationsMSL.PolymorphismMSL (translatePolymorphismInSpecs) where

import Control.Monad.State (evalState)
import Data.Generics.Uniplate.Data (transformBi)
import Data.Set qualified as Set
import Move.AST
import Move.Translations.Polymorphism (castExpr, insertCasting, rewriteTypeAsData)
import Move.Translations.TraversalUtils (TraversalMapper, traversalIdentity, traverseRootPostOrderMSL)
import Move.Translations.Utils (iterateWithOthers)

-- |
-- MSL polymorphism pass (doc/msl.md, step 6), the MSL counterpart of `translatePolymorphismInRoot`.
-- To be run after `rewriteMSLBuiltinsAsIR`. It removes the type parameters of the specs by replacing them with the
-- intermediate supertype `IntermediateTypeData`, adding the casts needed where generic and concrete types meet
-- (the 2026-12-09 deviation of doc/msl.md). In two phases:
--
-- 1. casts, resolved through `traverseRootPostOrderMSL`: every `IntermediateMSLGlobal a T tw` is wrapped into a
--    downcast `as_data(global) as T`, always, even for a concrete `T`, since the value read from the state is `Data`
--    (as `IntermediateMoveFrom` in the Move runtime mode); every other expression goes through `insertCasting`, so a call
--    of a generic library function gets its upcasts / downcasts. `IntermediateExists` and `IntermediateMSLOld` get no
--    cast. The `modifies` conditions get no cast: they keep the shape `modifies IntermediateMSLGlobal(..)` needed by
--    the frame check;
-- 2. substitution: in each function spec block, every occurrence of one of its type parameters (those of its
--    `SpecBTFAnnotations`, already renamed by `translateTParamsInSpecs`) in a `Type` becomes `IntermediateTypeData`:
--    type arguments, cast targets, struct literals, the types stored in the intermediate nodes and the parameter types.
--    The type witness expressions are not types and are left unchanged, as are the type parameters in the annotations
--    and the struct declarations.
--
-- No UUID is created (the casts are never on tuples), so the pass is a plain function on the roots.
-- Spec schemas must have been inlined already: a schema block is an error, as is a function spec block without
-- `SpecBTFAnnotations`
translatePolymorphismInSpecs :: [Root] -> [Root]
translatePolymorphismInSpecs roots =
  let casted = evalState (iterateWithOthers castingIterator roots) ()
   in map (mapTopLevels replaceTParamsWithData) casted
  where
    -- Adds the casts to a root, resolving the calls with the MSL library and the other roots
    castingIterator root otherRoots = return $ fst $ traverseRootPostOrderMSL insertCastingMSL traversalIdentity stripModifiesCast root 0 otherRoots

-- |
-- Applies the given function to every top level of a root
mapTopLevels :: (TopLevel -> TopLevel) -> Root -> Root
mapTopLevels f (RModule rModule@Module {moduleTopLevels}) = RModule rModule {moduleTopLevels = map f moduleTopLevels}
mapTopLevels f (RScript rScript@Script {scriptTopLevels}) = RScript rScript {scriptTopLevels = map f scriptTopLevels}

-- |
-- Expression mapper of the casting phase: downcasts every `IntermediateMSLGlobal` from `Data` to its stored type,
-- and delegates every other expression to `insertCasting` of the Move runtime mode (calls of generic functions)
insertCastingMSL :: TraversalMapper Expr AnnotatedUUID
insertCastingMSL expr@(IntermediateExprExpr (IntermediateMSLGlobal _ t _)) _scopes state = (castExpr expr IntermediateTypeData t state, state)
insertCastingMSL expr scopes state = insertCasting expr scopes state

-- |
-- Spec member mapper of the casting phase: removes the downcast that `insertCastingMSL` wrapped around the
-- `IntermediateMSLGlobal` of a `modifies` condition (the only expression the grammar allows there), so that the
-- condition keeps its plain shape for the frame check. Every other member is left unchanged
stripModifiesCast :: TraversalMapper SpecBlockMember AnnotatedUUID
stripModifiesCast
  ( SpecBlockMemberCondition
      condition@SpecCondition
        { specConditionKind = SpecConditionModifies,
          specConditionExpr = CastingTerm Casting {castingExpr = IntermediateExprExpr (IntermediateAsData global@(IntermediateExprExpr IntermediateMSLGlobal {}))}
        }
    )
  _scopes
  state = (SpecBlockMemberCondition condition {specConditionExpr = global}, state)
stripModifiesCast member _scopes state = (member, state)

-- |
-- Substitution phase on a single top level: in a function spec block, replaces each occurrence of its type parameters
-- with `IntermediateTypeData`. A spec schema or an unannotated function spec block is an error; every other top level
-- is left unchanged
replaceTParamsWithData :: TopLevel -> TopLevel
replaceTParamsWithData (TopLevelSpecBlock specBlock@SpecBlock {specBlockTarget}) = case specBlockTarget of
  SpecBlockTargetFunction _ (Just SpecBTFAnnotations {sbtpFunctionTypeParameters}) ->
    let tParamIdents = Set.fromList $ map typeIdentifier sbtpFunctionTypeParameters
     in TopLevelSpecBlock $ transformBi (rewriteTypeAsData tParamIdents) specBlock
  SpecBlockTargetFunction targetIdent Nothing ->
    error $ "Spec block target function not annotated (run `annotateSpecBlocks` first): " ++ show targetIdent
  SpecBlockTargetSchema schemaIdent _ ->
    error $ "Spec schema found by the MSL polymorphism pass (run `inlineSpecSchemas` first): " ++ show schemaIdent
replaceTParamsWithData topLevel = topLevel
