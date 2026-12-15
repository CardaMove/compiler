-- |
-- AST of the IR specification language, the target of the MSL on-chain mode (doc/msl.md; grammar in the PhD notes,
-- `latex/ir_grammar.tex`). Every Move script and module of the project is converted into an `IRRoot` by
-- `convertSpecsToIR` (`Move.TranslationsMSL.IRConversion`): a spec block of a script becomes an `IRSpecification`,
-- a struct of a module an `IRNamedStruct` or an `IRPositionalStruct`.
--
-- Names declared by another root are written `AliasedNameAccessChain root x` (printed `root.x`), `root` being the
-- identifier of that root (e.g. `module_0xbe7_bet`), which the root imports.
--
-- NOTE: for now the IR reuses `Expr`, `Type` and `Identifier` of the Move AST (`Move.AST`) instead of having its own
-- expression and type syntax. The compiled expressions use only a subset of them: no `old`, `global` or `exists`
-- node is left, the state primitives being the plain calls `global_IR(a, tw, s)` and `exists_IR(a, tw, s)`; a call of
-- `aptos_framework::timestamp::spec_now_seconds`, which reads the state too, is `spec_now_seconds(s)`
module IRSpecificationLang.IR_AST
  ( IRRoot (..),
    IRSpecification (..),
    IRSpecificationParameter (..),
    IRSpecificationLet (..),
    IRSpecificationCondition (..),
    IRNamedStruct (..),
    IRPositionalStruct (..),
  )
where

import Data.Data (Data, Typeable)
import Move.AST (Expr, Identifier, Type, NamedField)

-- |
-- Root of the IR: the conversion of a single Move script or module.
--
-- It holds the identifier of the root, along with its imports, struct declarations and specifications
data IRRoot
  = IRRoot
  { -- | `script_<i>` for the i-th script (from 0), `module_<address>_<module>` for a module
    irRootIdentifier :: Identifier,
    -- | The identifiers of the imported modules (`module_<address>_<module>`). Library modules are imported like the
    -- others, although no root declares them: the Aiken generator links them to the Aiken library
    irRootImports :: [Identifier],
    -- | In the order of the module (empty for a script)
    irRootNamedStructs :: [IRNamedStruct],
    -- | In the order of the module (empty for a script)
    irRootPositionalStructs :: [IRPositionalStruct],
    -- | In the order of the script (empty for a module: the module specs are skipped)
    irRootSpecifications :: [IRSpecification]
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- |
-- Represents a specification defined in the IR specification language
--
-- It includes the name of the specification, along with its type parameters, all the parameters (including type witnesses)
-- and the pair of states (s_i, s_f)
--
-- It distinguishes between variable declarations and all conditions
data IRSpecification
  = IRSpecification
  { specIRIdentifier :: Identifier,
    -- | The type parameters of the target function, as renamed by the type witness pass (`tw_<snake>`), in order;
    -- each has its witness among the parameters. No type of the specification refers to them any more (they became
    -- `Data` in the polymorphism pass)
    specIRTypeParams :: [Identifier],
    specIRParameters :: [IRSpecificationParameter],
    specIRStateIdentifiers :: (IRSpecificationParameter, IRSpecificationParameter),
    -- | In the order of the spec block
    specIRLets :: [IRSpecificationLet],
    -- | In the order of the spec block
    specIRConditions :: [IRSpecificationCondition]
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- |
-- Represents a specification parameter in the IR specification language
newtype IRSpecificationParameter
  = IRSpecificationParameter (Identifier, Type)
  deriving (Eq, Show, Read, Data, Typeable)

-- |
-- Represents a variable declaration in the IR specification language
--
-- It is assumed that the right value is already compiled with the correct evaluation state (pre or post)
data IRSpecificationLet
  = IRSpecificationLet
  { specIRLetIdentifier :: Identifier,
    specIRLetExpr :: Expr,
    -- | Not inferred yet: always `Nothing` for now
    specIRLetType :: Maybe Type
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- |
-- Represents a boolean condition in the IR specification language
--
-- It is assumed that the condition is already compiled with the correct evaluation state (pre or post)
newtype IRSpecificationCondition = IRSpecificationCondition Expr
  deriving (Eq, Show, Read, Data, Typeable)


-- |
-- Represents a declaration of a named struct (type parameters: identifiers only, phantom flags and abilities dropped)
data IRNamedStruct
  = IRNamedStruct
  { irNamedStructIdentifier :: Identifier,
    irNamedStructTypeParameters :: [Identifier],
    irNamedStructFields :: [NamedField]
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- |
-- Represents a declaration of a positional struct: as `IRNamedStruct`, but its fields are just their types
data IRPositionalStruct
  = IRPositionalStruct
  { irPositionalStructIdentifier :: Identifier,
    irPositionalStructTypeParameters :: [Identifier],
    irPositionalStructFields :: [Type]
  }
  deriving (Eq, Show, Read, Data, Typeable)
