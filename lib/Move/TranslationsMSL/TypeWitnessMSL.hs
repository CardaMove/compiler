module Move.TranslationsMSL.TypeWitnessMSL (translateTParamsInSpecs) where

import Control.Monad.State (State)
import Data.Generics.Uniplate.Data (transformBi)
import Data.Map qualified as Map
import Move.AST
import Move.Translations.TraversalUtils (traversalIdentity, traverseRootPostOrderMSL)
import Move.Translations.TypeWitness (assertRenamed, helperTrTypes, mapTParamToFParam, rewriteFunctionCalls, toSnake)
import Move.Translations.Utils (iterateWithOthers)

-- |
-- MSL type witness pass (doc/msl.md, step 6), the MSL counterpart of `translateTParamsInRoot`.
-- To be run after `annotateBindingsWithUUID`, continuing its UUID counter.
--
-- Each function spec block gets one type witness parameter per type parameter of its target function, appended to the
-- parameters in its `SpecBTFAnnotations` and named as the type parameter in snake_case with a `tw_` prefix (`toSnake`).
-- The type parameters are kept, renamed the same way, and so is every occurrence of them inside the spec block.
-- Then every call with type arguments (the spec built-ins `global`, `exists`, `publish`, `remove`, and library functions)
-- gets one type witness argument per type argument, appended last; `old(e)` has no type arguments and gets none.
-- Struct type parameters are renamed as `translateTParamsInRoot` does. Spec schemas must have been inlined already:
-- a schema block is an error, as is a function spec block without `SpecBTFAnnotations`
translateTParamsInSpecs :: [Root] -> State Int [Root]
translateTParamsInSpecs roots = do
  -- First, rewrite the spec blocks and the struct declarations
  rewritten <- mapM rewriteRoot roots
  -- Then, rewrite the calls. This needs the type witnesses to already be among the spec parameters, hence in scope
  iterateWithOthers callsIterator rewritten
  where
    -- Rewrites the calls of a root, resolving them with the MSL library
    callsIterator :: Root -> [Root] -> State Int Root
    callsIterator root otherRoots = return $ fst $ traverseRootPostOrderMSL rewriteFunctionCalls traversalIdentity traversalIdentity root () otherRoots

    -- Rewrites every top level of a root
    rewriteRoot :: Root -> State Int Root
    rewriteRoot (RModule rModule@Module {moduleTopLevels}) = do
      topLevels <- mapM rewriteTopLevel moduleTopLevels
      return $ RModule rModule {moduleTopLevels = topLevels}
    rewriteRoot (RScript rScript@Script {scriptTopLevels}) = do
      topLevels <- mapM rewriteTopLevel scriptTopLevels
      return $ RScript rScript {scriptTopLevels = topLevels}

-- |
-- Rewrites a single top level: adds the type witness parameters to a function spec block and renames its type parameters,
-- renames the type parameters of a struct declaration, and leaves every other top level unchanged
rewriteTopLevel :: TopLevel -> State Int TopLevel
rewriteTopLevel (TopLevelSpecBlock specBlock@SpecBlock {specBlockTarget}) = case specBlockTarget of
  SpecBlockTargetFunction targetIdent (Just annotations@SpecBTFAnnotations {sbtpFunctionTypeParameters, sbtfFunctionParameters}) -> do
    let renames = typeParameterRenames sbtpFunctionTypeParameters
    -- One fresh witness parameter per type parameter, after the parameters of the target function
    witnessParameters <- mapM mapTParamToFParam sbtpFunctionTypeParameters
    let annotations' =
          annotations
            { sbtpFunctionTypeParameters = map (assertRenamed renames) sbtpFunctionTypeParameters,
              sbtfFunctionParameters = sbtfFunctionParameters ++ witnessParameters
            }
        specBlock' = specBlock {specBlockTarget = SpecBlockTargetFunction targetIdent (Just annotations')}
    -- Rename every type occurrence of the type parameters, in the parameters and in the members
    return $ TopLevelSpecBlock $ transformBi (helperTrTypes renames) specBlock'
  SpecBlockTargetFunction targetIdent Nothing ->
    error $ "Spec block target function not annotated (run `annotateSpecBlocks` first): " ++ show targetIdent
  SpecBlockTargetSchema schemaIdent _ ->
    error $ "Spec schema found by the MSL type witness pass (run `inlineSpecSchemas` first): " ++ show schemaIdent
rewriteTopLevel (TopLevelNamedStruct namedStruct@NamedStruct {namedStructTypeParameters, namedStructFields}) =
  let renames = typeParameterRenames namedStructTypeParameters
   in return $
        TopLevelNamedStruct
          namedStruct
            { namedStructTypeParameters = map (assertRenamed renames) namedStructTypeParameters,
              namedStructFields = transformBi (helperTrTypes renames) namedStructFields
            }
rewriteTopLevel (TopLevelPositionalStruct positionalStruct@PositionalStruct {positionalStructTypeParameters, positionalStructFields}) =
  let renames = typeParameterRenames positionalStructTypeParameters
   in return $
        TopLevelPositionalStruct
          positionalStruct
            { positionalStructTypeParameters = map (assertRenamed renames) positionalStructTypeParameters,
              positionalStructFields = transformBi (helperTrTypes renames) positionalStructFields
            }
rewriteTopLevel topLevel = return topLevel

-- |
-- Maps the identifier of each type parameter to its type witness name (snake_case, `tw_` prefix)
typeParameterRenames :: [TypeParameter] -> Map.Map Identifier Identifier
typeParameterRenames typeParameters = Map.fromList [(typeIdentifier tp, toSnake $ typeIdentifier tp) | tp <- typeParameters]
