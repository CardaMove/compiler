-- |
-- AST of the IR specification language, the target of the MSL on-chain mode (doc/msl.md; grammar in the PhD notes,
-- `latex/ir_grammar.tex`). A spec block of an MSL script is converted into an `IRSpecification` by
-- `convertSpecsToIR` (`Move.TranslationsMSL.IRConversion`).
--
-- NOTE: for now the IR reuses `Expr`, `Type` and `Identifier` of the Move AST (`Move.AST`) instead of having its own
-- expression and type syntax. The compiled expressions use only a subset of them: no `old`, `global` or `exists`
-- node is left, the state primitives being the plain calls `global_IR(s, tw, a)` and `exists_IR(s, tw, a)`
module IRSpecificationLang.IR_AST
  ( IRRoot (..),
    IRSpecification (..),
    IRSpecificationParameter (..),
    IRSpecificationLet (..),
    IRSpecificationCondition (..),
    IRNamedStruct (..),
  )
where

import Data.Data (Data, Typeable)
import Move.AST (Expr, Identifier, Type, NamedField)

-- |
-- Root of the IR: the conversion of a single Move script (Move modules are not converted).
--
-- It holds the identifier of the roor, along with imports, struct declaration and specifications
data IRRoot
  = IRRoot
  { 
    irRootIdentifier :: Identifier,
    irRootImports :: [Identifier],
    irRootNamedStructs :: [IRNamedStruct],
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
-- Represents a declaration of a named struct
data IRNamedStruct
  = IRNamedStruct
  {
    irNamedStructIdentifier :: Identifier,
    irNamedStructTypeParameters :: [Identifier],
    irNamedStructFields :: [NamedField]
  }
  deriving (Eq, Show, Read, Data, Typeable)
