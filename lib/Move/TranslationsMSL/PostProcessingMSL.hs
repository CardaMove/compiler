-- |
-- Post processing of the MSL pipeline (doc/msl.md, step 6): handles the Aiken-related quirks on the roots (scripts and
-- modules) before the conversion to the IR specification language
module Move.TranslationsMSL.PostProcessingMSL (postProcessRootsMSL) where

import Data.Generics.Uniplate.Data (transformBi, universeBi)
import qualified Data.Set as Set
import Move.AST
import Move.Loader.Loader (AddrAssociations)
import Move.Translations.PostProcessing
  ( lowercaseAddress,
    normalizeModule,
    normalizeUnaliasedNameAccessChain,
    resolveNamedAddress,
  )
import Move.Translations.Utils (aptosFrameworkLibAddress, stdLibAddress, utilsLibAddress)
import Move.TranslationsMSL.NameResolution
  ( ModuleKey,
    RootContext (..),
    buildRootContext,
    qualifyFor,
    resolveName,
    rootTopLevels,
    withTopLevels,
  )

-- |
-- MSL post processing pass, run after `rewriteImplications` and before `convertSpecsToIR`, on every root (scripts and
-- modules). It must follow every scope-based pass, since it drops the uses and renames the modules. On each root:
--
-- 1. every name access chain is fully qualified, resolved syntactically against the root's uses and top levels
--    (`resolveName`): an imported name becomes `A::m::x`, a name of the root's own module (`Self::x` included) stays
--    local, an unresolved name (variable, primitive type, built-in) is unchanged;
-- 2. library names are mapped: `std::signer::address_of` to `utils::signer_utils::address_of_IR`,
--    `aptos_framework::coin::X` to `utils::coin_utils::X`; `aptos_framework::timestamp` names are left as they are;
-- 3. named addresses are resolved (`resolveNamedAddress`; `utils`, `std`, `aptos_framework` kept, others an error);
-- 4. module identifiers (declarations and chains) and hex addresses (everywhere, chains included) are lowercased;
-- 5. the chain of every type witness becomes the bare struct name (it is the runtime key; clashes not considered);
-- 6. every user `use` is removed, and one module import per module referenced by a qualified chain (own module
--    excluded) is added first. No member import is added (user 2026-12-14): the Aiken names of the IR's primitive
--    types (`Addr`, `TWitness`, `Signer`, ...) are imported by the generator of the IR.
--
-- No scope and no UUID are needed. Shadowing is ignored: a variable named like an imported member is qualified
postProcessRootsMSL :: AddrAssociations -> [Root] -> [Root]
postProcessRootsMSL addrAssoc roots = zipWith postProcess [0 ..] roots
  where
    -- Applies the steps of the pass to a single root
    postProcess :: Int -> Root -> Root
    postProcess index root =
      let context = buildRootContext index root
          qualified = transformBi (qualifyChain context) root
          mapped = transformBi mapLibraryChain qualified
          resolved = transformBi (resolveNamedAddress addrAssoc) mapped
          -- `normalizeUnaliasedNameAccessChain` keeps the chain addresses, so every address is lowercased explicitly
          lowercased = transformBi lowercaseAddress $ transformBi normalizeModule $ transformBi normalizeUnaliasedNameAccessChain resolved
          witnesses = transformBi bareWitness lowercased
       in regenerateImports witnesses

-- |
-- Qualifies a name access chain written in the given root: imported names become fully qualified, names of the root's
-- own module (or script) stay local, unresolved names are returned unchanged
qualifyChain :: RootContext -> NameAccessChain -> NameAccessChain
qualifyChain context@RootContext {rcModule} nac = maybe nac (qualifyFor rcModule rcModule) (resolveName context nac)

-- |
-- Maps the qualified names of the Move library to the names of the custom Aiken library:
-- `std::signer::address_of` to `utils::signer_utils::address_of_IR`, `aptos_framework::coin::X` to `utils::coin_utils::X`
mapLibraryChain :: NameAccessChain -> NameAccessChain
mapLibraryChain (UnaliasedNameAccessChain address (Identifier "signer") (Identifier "address_of"))
  | address == stdLibAddress = UnaliasedNameAccessChain utilsLibAddress (Identifier "signer_utils") (Identifier "address_of_IR")
mapLibraryChain (UnaliasedNameAccessChain address (Identifier "coin") ident)
  | address == aptosFrameworkLibAddress = UnaliasedNameAccessChain utilsLibAddress (Identifier "coin_utils") ident
mapLibraryChain nac = nac

-- |
-- Reduces the chain of a type witness to the bare struct name, the runtime key of the type
-- (e.g. `0xbe7::bet::Round` becomes `Round`)
bareWitness :: IntermediateTypeWitnessExpr -> IntermediateTypeWitnessExpr
bareWitness (IntermediateTypeWithnessC nac args) = IntermediateTypeWithnessC (LocalNameAccessChain $ chainName nac) args
  where
    -- The last identifier of a chain
    chainName :: NameAccessChain -> Identifier
    chainName (LocalNameAccessChain ident) = ident
    chainName (AliasedNameAccessChain _ ident) = ident
    chainName (UnaliasedNameAccessChain _ _ ident) = ident
bareWitness tw = tw

-- |
-- Removes every `use` of the root and adds, first, one module import per module referenced by a qualified chain of the
-- root (sorted, without duplicates), excluding the root's own module
regenerateImports :: Root -> Root
regenerateImports root =
  let ownModule = case root of
        RModule Module {moduleAddress, moduleIdentifier} -> [(moduleAddress, moduleIdentifier)]
        RScript _ -> []
      referenced = Set.fromList [(address, moduleIdent) | UnaliasedNameAccessChain address moduleIdent _ <- universeBi root] :: Set.Set ModuleKey
      imported = Set.toAscList $ referenced `Set.difference` Set.fromList ownModule
      moduleUse (address, moduleIdent) = Use {useAddress = address, useIdentifier = moduleIdent, useAlias = Nothing, useMembers = []}
      newUses = map (TopLevelUse . moduleUse) imported
   in withTopLevels root (newUses ++ filter (not . isUse) (rootTopLevels root))
  where
    -- Checks if a top level is a `use`
    isUse :: TopLevel -> Bool
    isUse (TopLevelUse _) = True
    isUse _ = False
