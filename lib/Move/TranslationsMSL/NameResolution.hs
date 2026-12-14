-- |
-- Syntactic name resolution shared by the MSL passes (`inlineSpecSchemas`, `postProcessRootsMSL`).
--
-- A name written in a root is resolved using only the root's own top level declarations and its `use` declarations
-- (no scopes, so a local variable shadowing an imported name is not recognised)
module Move.TranslationsMSL.NameResolution
  ( ModuleKey,
    RootContext (..),
    ResolvedName (..),
    buildRootContext,
    rootTopLevels,
    withTopLevels,
    resolveName,
    qualifyFor,
  )
where

import qualified Data.Set as Set
import Data.Maybe (fromMaybe, mapMaybe)
import Move.AST

-- | The address and identifier of a module
type ModuleKey = (Address, Identifier)

-- | What the MSL passes need to know about a root to resolve the names written in it
data RootContext = RootContext
  { -- | Position of the root in the list of roots
    rcIndex :: Int,
    -- | The module key, Nothing for a script
    rcModule :: Maybe ModuleKey,
    -- | The top level uses of the root
    rcUses :: [Use],
    -- | The names declared by the top levels of the root (structs, functions, constants, spec schemas)
    rcTopLevelNames :: Set.Set Identifier
  }

-- | A name resolved in the context of a root
data ResolvedName
  = -- | Declared by the root itself
    ResolvedOwn Identifier
  | -- | Declared by the given module (possibly not part of the project)
    ResolvedQualified Address Identifier Identifier

-- |
-- Builds the context of a root, used to resolve the names written in it
buildRootContext :: Int -> Root -> RootContext
buildRootContext index root =
  RootContext
    { rcIndex = index,
      rcModule = case root of
        RModule Module {moduleAddress, moduleIdentifier} -> Just (moduleAddress, moduleIdentifier)
        RScript _ -> Nothing,
      rcUses = [u | TopLevelUse u <- rootTopLevels root],
      rcTopLevelNames = Set.fromList $ mapMaybe topLevelName (rootTopLevels root)
    }
  where
    -- The name declared by a top level, if any
    topLevelName :: TopLevel -> Maybe Identifier
    topLevelName (TopLevelNamedStruct NamedStruct {namedStructIdentifier}) = Just namedStructIdentifier
    topLevelName (TopLevelPositionalStruct PositionalStruct {positionalStructIdentifier}) = Just positionalStructIdentifier
    topLevelName (TopLevelFunction Function {functionName}) = Just functionName
    topLevelName (TopLevelConstant Constant {constantIdentifier}) = Just constantIdentifier
    topLevelName (TopLevelSpecBlock SpecBlock {specBlockTarget = SpecBlockTargetSchema ident _}) = Just ident
    topLevelName _ = Nothing

-- |
-- Returns the top levels of a root
rootTopLevels :: Root -> [TopLevel]
rootTopLevels (RModule Module {moduleTopLevels}) = moduleTopLevels
rootTopLevels (RScript Script {scriptTopLevels}) = scriptTopLevels

-- |
-- Replaces the top levels of a root
withTopLevels :: Root -> [TopLevel] -> Root
withTopLevels (RModule m) topLevels = RModule m {moduleTopLevels = topLevels}
withTopLevels (RScript s) topLevels = RScript s {scriptTopLevels = topLevels}

-- |
-- Resolves a name written in the given root, using only its uses and its top level declarations.
-- Returns Nothing if the name is not declared nor imported (e.g. a variable, a primitive type or a built-in)
resolveName :: RootContext -> NameAccessChain -> Maybe ResolvedName
resolveName RootContext {rcUses, rcTopLevelNames} (LocalNameAccessChain ident)
  | ident `Set.member` rcTopLevelNames = Just $ ResolvedOwn ident
  | otherwise =
      case [ ResolvedQualified useAddress useIdentifier useMemberIdentifier
             | Use {useAddress, useIdentifier, useMembers} <- rcUses,
               UseMember {useMemberIdentifier, useMemberUseAlias} <- useMembers,
               useMemberIdentifier /= Identifier "Self",
               fromMaybe useMemberIdentifier useMemberUseAlias == ident
           ] of
        resolved : _ -> Just resolved
        [] -> Nothing
resolveName RootContext {rcModule, rcUses} (AliasedNameAccessChain qualifier ident)
  | qualifier == Identifier "Self", Just _ <- rcModule = Just $ ResolvedOwn ident
  | otherwise =
      case [ResolvedQualified useAddress useIdentifier ident | use@Use {useAddress, useIdentifier} <- rcUses, qualifier `elem` moduleAliases use] of
        resolved : _ -> Just resolved
        [] -> Nothing
  where
    -- The names a use makes the imported module reachable with
    moduleAliases :: Use -> [Identifier]
    moduleAliases Use {useIdentifier, useAlias, useMembers} =
      maybe [useIdentifier] pure useAlias ++ [alias | UseMember {useMemberIdentifier = Identifier "Self", useMemberUseAlias = Just alias} <- useMembers]
resolveName _ (UnaliasedNameAccessChain address moduleIdent ident) = Just $ ResolvedQualified address moduleIdent ident

-- |
-- Builds the name access chain referring, from a root whose module is `fromModule`, to a name resolved
-- in a root whose module is `declModule` (Nothing for scripts).
-- A name of `fromModule` itself, or of a script, stays local; any other name is fully qualified
qualifyFor :: Maybe ModuleKey -> Maybe ModuleKey -> ResolvedName -> NameAccessChain
qualifyFor fromModule declModule resolved = case resolved of
  ResolvedQualified address moduleIdent ident -> qualified address moduleIdent ident
  ResolvedOwn ident -> case declModule of
    Nothing -> LocalNameAccessChain ident
    Just (address, moduleIdent) -> qualified address moduleIdent ident
  where
    -- Qualifies a name of the given module, unless it is `fromModule`
    qualified :: Address -> Identifier -> Identifier -> NameAccessChain
    qualified address moduleIdent ident
      | Just (address, moduleIdent) == fromModule = LocalNameAccessChain ident
      | otherwise = UnaliasedNameAccessChain address moduleIdent ident

