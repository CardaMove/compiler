{-# LANGUAGE DeriveDataTypeable #-}

module Move.AST where

import Data.Data (Data, Typeable)

-- Below comments are extracted from the Move grammar as found on
-- https://github.dev/move-language/move/blob/main/language/move-compiler/src/parser/syntax.reverse
--
-- It is not complete but gives an high-level view of how an Expression is parsed by the Move compiler
-- Rules marked as "spec only" refer to Move specification language and for now are not considered by this parser

--      Exp =
--            <LambdaBindList> <Exp>        spec only
--          | <Quantifier>                  spec only
--          | <BinOpExp>
--          | <UnaryExp> "=" <Exp>

--      BinOpExp =
--          <BinOpExp> <BinOp> <BinOpExp>
--          | <UnaryExp>
--      BinOp = (listed from lowest to highest precedence)
--          "==>"                                       spec only, supported by this compiler
--          | "||"
--          | "&&"
--          | "==" | "!=" | '<' | ">" | "<=" | ">="
--          | ".."                                      spec only
--          | "|"
--          | "^"
--          | "&"
--          | "<<" | ">>"
--          | "+" | "-"
--          | "*" | "/" | "%"

--      UnaryExp =
--          "!" <UnaryExp>
--          | "&mut" <UnaryExp>
--          | "&" <UnaryExp>
--          | "*" <UnaryExp>
--          | "move" <Var>
--          | "copy" <Var>
--          | <DotOrIndexChain>

--      DotOrIndexChain =
--          <DotOrIndexChain> "." <Identifier>
--          | <DotOrIndexChain> "[" <Exp> "]"                      spec only
--          | <Term>

--      Term =
--          "break"
--          | "continue"
--          | "vector" ('<' Comma<Type> ">")? "[" Comma<Exp> "]"
--          | <NameExp>               -- FIXME: TODO: Inferred from the Move compiler: represents a variable, a function call, a literal struct
--          | <Value>
--          | "(" Comma<Exp> ")"
--          | "(" <Exp> ":" <Type> ")"
--          | "(" <Exp> "as" <Type> ")"
--          | "{" <Sequence>
--          | "if" "(" <Exp> ")" <Exp> "else" "{" <Exp> "}"     -- FIXME: can be removed
--          | "if" "(" <Exp> ")" "{" <Exp> "}"                  -- FIXME: can be removed
--          | "if" "(" <Exp> ")" <Exp> ("else" <Exp>)?
--          | "while" "(" <Exp> ")" "{" <Exp> "}"         -- FIXME: can be removed
--          | "while" "(" <Exp> ")" <Exp> (SpecBlock)?    -- FIXME: ignoring SpecBlock
--          | "loop" <Exp>
--          | "loop" "{" <Exp> "}"      -- FIXME: can be removed
--          | "return" "{" <Exp> "}"    -- FIXME: simplified with Sequence
--          | "return" <Exp>?
--          | "abort" "{" <Exp> "}"     -- FIXME: can be removed
--          | "abort" <Exp>

--      Value =
--          "@" <LeadingAccessName>
--          | "true"
--          | "false"
--          | <Number>
--          | <NumberTyped>
--          | <ByteString>

--      NameExp =
--          <NameAccessChain> <OptionalTypeArgs> "{" Comma<ExpField> "}"
--          | <NameAccessChain> <OptionalTypeArgs> "(" Comma<Exp> ")"
--          | <NameAccessChain> "!" "(" Comma<Exp> ")"
--          | <NameAccessChain> <OptionalTypeArgs>

--      ExpField = <Field> <":" <Exp>>?

--      NameAccessChain = <LeadingNameAccess> ( "::" <Identifier> ( "::" <Identifier> )? )?

--      Type =
--          <NameAccessChain> ('<' Comma<Type> ">")?
--          | "&" <Type>
--          | "&mut" <Type>
--          | "|" Comma<Type> "|" Type   (spec only)
--          | "(" Comma<Type> ")"

--      UseDecl =
--          "use" <ModuleIdent> <UseAlias> ";" |
--          "use" <ModuleIdent> :: <UseMember> ";" |
--          "use" <ModuleIdent> :: "{" Comma<UseMember> "}" ";"

--      Sequence = <UseDecl>* (<SequenceItem> ";")* <Exp>? "}"

--      SequenceItem =
--          <Exp>
--          | "let" <BindList> (":" <Type>)? ("=" <Exp>)?

--      BindList =
--          <Bind>
--          | "(" Comma<Bind> ")"

--      Bind =
--          <Var>
--          | <NameAccessChain> <OptionalTypeArgs> "{" Comma<BindField> "}" -- FIXME: Move compiler is missing binding to positional struct

--      BindField = <Field> <":" <Bind>>?

--      FunctionDecl =      -- FIXME: this definition is missing lot of tokens
--          "fun"
--          <FunctionDefName> "(" Comma<Parameter> ")"
--          (":" <Type>)?
--          ("acquires" <NameAccessChain> ("," <NameAccessChain>)*)?
--          ("{" <Sequence> "}" | ";")
--
--
--

-- Below is the grammar for the MSL extracted from the same repository linked above
--
-- Note: Here it is annotated only the subset of the MSL grammar relevant for this project

--      SpecBlock =
--          "spec" <SpecBlockTarget> "{" SpecBlockMember* "}"

--      SpecBlockTarget =
--          <Identifier>
--          | "schema" <Identifier> <OptionalTypeParameters>            -- OptionalTypeParameters are defined in the Parser.y

--      SpecBlockMember = 
--          <SpecCondition>
--          | <SpecVariable>
--          | <SpecInclude>
--          | <SpecPragma>
--          | <SpecLet>

--      SpecInclude = "include" <Exp> ";"                               -- Note: any expression is allowed here

--      SpecPragma = "pragma" Comma<SpecPragmaProperty> ";"             -- Note: the pragma properties are not relevant for this compiler and can just be skipped

--      SpecPragmaProperty = <Identifier> ( "=" ( <Value> | <NameAccessChain> ) )?

--      SpecLet =  "let" [ "post" ] <Identifier> "=" <Exp> ";"

--      SpecCondition =
--          ("ensures" | "aborts_if" | "modifies") <Exp> ";"

--      SpecVariable =
--          <Identifier> <OptionalTypeParameters> ":" <Type> ";"

-- | Root of the AST. Can either be a module or a script
data Root
  = RModule Module
  | RScript Script
  deriving (Eq, Show, Read, Data, Typeable)

-- | A module consists in an address, identifier and top level elements
data Module
  = Module
  { moduleAddress :: Address,
    moduleIdentifier :: Identifier,
    -- Top levels are ordered from top to bottom
    moduleTopLevels :: [TopLevel]
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- | A script is similar to a Module, but without an identifier and with a subset of top levels allowed
newtype Script
  = Script
  { scriptTopLevels :: [TopLevel]
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- | An identifier is a name of a variable or module
newtype Identifier
  = Identifier String
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | Represents any top level construct
data TopLevel
  = TopLevelUse Use
  | TopLevelFriend Friend
  | TopLevelNamedStruct NamedStruct
  | TopLevelPositionalStruct PositionalStruct
  | TopLevelFunction Function
  | TopLevelConstant Constant
  | TopLevelSpecBlock SpecBlock
  deriving (Eq, Show, Read, Data, Typeable)

-- | A spec block of the Move Specification Language (MSL)
--
-- Example: `spec my_func { let x = 1; ensures result == x; }`
data SpecBlock
  = SpecBlock
  { specBlockTarget :: SpecBlockTarget,
    -- Members are ordered from top to bottom. Pragmas are not kept
    specBlockMembers :: [SpecBlockMember],
    specBlockUUID :: Maybe AnnotatedUUID
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- | What a spec block refers to: a function (by name) or a new schema declaration
--
-- Examples: `spec my_func {...}`, `spec schema MySchema<T> {...}`
data SpecBlockTarget
  = SpecBlockTargetFunction Identifier (Maybe SpecBTFAnnotations)
  | SpecBlockTargetSchema Identifier [TypeParameter]
  deriving (Eq, Show, Read, Data, Typeable)

-- |
-- Contains informations regarding the function whose specification refers
-- specifically its type parameters and parameters
data SpecBTFAnnotations
  = SpecBTFAnnotations{
    sbtpFunctionTypeParameters :: [TypeParameter],
    sbtfFunctionParameters :: [Parameter]
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- | A member of a spec block. Pragmas are skipped by the parser, so they have no constructor
data SpecBlockMember
  = SpecBlockMemberCondition SpecCondition
  | SpecBlockMemberVariable SpecVariable
  | -- | `include <Exp>;`, where the expression is usually a schema (named struct syntax),
    -- possibly behind an implication: `include p ==> MySchema { a: 1 };`
    SpecBlockMemberInclude Expr
  | SpecBlockMemberLet SpecLet
  deriving (Eq, Show, Read, Data, Typeable)

-- | A condition (predicate) of a spec block. Kept distinct from expressions
--
-- Example: `aborts_if !exists<R>(addr);`
data SpecCondition
  = SpecCondition
  { specConditionKind :: SpecConditionKind,
    specConditionExpr :: Expr
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- | The kinds of spec conditions supported
data SpecConditionKind
  = SpecConditionEnsures
  | SpecConditionAbortsIf
  | SpecConditionModifies
  deriving (Eq, Show, Read, Data, Typeable)

-- | A `let` in a spec block. A `let post` is evaluated in the post-state
--
-- Examples: `let a = global<R>(addr);`, `let post b = global<R>(addr);`
data SpecLet
  = SpecLet
  { specLetIsPost :: Bool,
    specLetIdentifier :: Identifier,
    specLetExpr :: Expr,
    specLetUUID :: Maybe AnnotatedUUID
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- | A variable declaration in a spec block, used by schemas to declare their parameters
--
-- Example: `amount: u64;`
data SpecVariable
  = SpecVariable
  { specVariableIdentifier :: Identifier,
    specVariableTypeParameters :: [TypeParameter],
    specVariableType :: Type,
    specVariableUUID :: Maybe AnnotatedUUID
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | Using another module
data Use
  = Use
  { useAddress :: Address,
    useIdentifier :: Identifier,
    useAlias :: Maybe Identifier,
    useMembers :: [UseMember]
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A use can include specific members, each with an optional alias
data UseMember
  = UseMember
  { useMemberIdentifier :: Identifier,
    useMemberUseAlias :: Maybe Identifier
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | Friend with another module
data Friend = 
  FriendUnaliased Address Identifier
  | FriendAliased Identifier
  deriving (Eq, Show, Read, Data, Typeable)

-- | Definition of a struct type
--
-- Example: `struct MyStruct<...>{ field1: type1, field2: type2 }`
data NamedStruct
  = NamedStruct
  { namedStructIdentifier :: Identifier,
    namedStructTypeParameters :: [TypeParameter],
    namedStructAbilities :: [Ability],
    namedStructFields :: [NamedField]
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- | Definition of a positional struct
--
-- Example: `struct MyPositionalStruct<...>(type1, type2);`
data PositionalStruct
  = PositionalStruct
  { positionalStructIdentifier :: Identifier,
    positionalStructTypeParameters :: [TypeParameter],
    positionalStructAbilities :: [Ability],
    positionalStructFields :: [PositionalField]
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- | Abilities of a struct
data Ability
  = Copy
  | Drop
  | Key
  | Store
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | Named fields are field definitions inside a "normal" (named) struct
--
-- Example: `struct MyStruct<...>{ field1: type1, field2: type2 }`
data NamedField
  = NamedField
  { fieldIdentifier :: Identifier,
    fieldType :: Type
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | Positional fields are field definitions inside a positional struct
--
-- Example: `struct MyPositionalStruct<...>(type1, type2);`
newtype PositionalField = PositionalField Type
  deriving (Eq, Show, Read, Data, Typeable)

-- | Represents any type: type constructow with arguments, reference types, tuple types
--
-- See grammar comment for Type
--
-- Also includes a special `TypeUnknown` to be used when the type can not be inferred
data Type
  = TypeConstructor NameAccessChain [Type]
  | TypeImmutableRef Type
  | TypeMutableRef Type
  | TypeTuple [Type]
  | TypeUnknown
  | IntermediateTypeScopes
  | -- |
    -- Represents a function type, optionally with type params
    --
    -- Type parameters are returned as identifiers in the first element
    --
    -- The second element contains the parameters and return type of the function
    --
    -- Example: `fun my_fun<A>(b: B, c: C): D<A>`
    TypeArrow [Identifier] [Type]
  | -- |
    -- Intermediate type used for named struct declarations.
    --
    -- It includes the name of the type parameters and all the nested fields.
    --
    -- NOTE: This type should only be used for declarations. All variables that resolve to a struct should instead use the TypeConstructor,
    -- this is because this type acs only as a way to keep the nested fields of a struct declaration and to resolve their type
    IntermediateTypeNamedStructDeclaration [Identifier] [NamedField]
  | IntermediateTypeWitnessType
  | IntermediateTypeData
  -- |
  -- Intermediate type used for spec schema blocks.
  --
  -- It includes the name of the type parameters and all the schema variables declared in it
  | IntermediateTypeSpecSchema [Identifier] [SpecVariable]
  -- |
  -- Intermediate type of the two reserved state parameters (`s_i` and `s_f`) of a specification of the IR
  -- specification language (MSL mode, `convertSpecsToIR`), as `IntermediateTypeScopes` is for the CPS parameter
  | IntermediateTypeState
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A function declaration
--
-- Example: `public entry my_func<...>(a: A, b: B): u64 acquires B {...}`
data Function
  = Function
  { functionHasNativeModifier :: Bool,
    functionVisibilityModifier :: Maybe VisibilityModifier,
    functionHasEntryModifier :: Bool,
    functionName :: Identifier,
    functionTypeParameters :: [TypeParameter],
    functionParameters :: [Parameter],
    functionReturnType :: Maybe Type,
    functionAcquires :: [NameAccessChain],
    functionBody :: Maybe Sequence,
    functionUUID :: Maybe AnnotatedUUID
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- | Function visibility modifier
data VisibilityModifier
  = VisibilityModifierPublic
  | VisibilityModifierPackage
  | VisibilityModifierFriend
  deriving (Eq, Show, Read, Data, Typeable)

-- | A Type parameter in any declaration (struct, function)
--
-- Example: `struct MyStruct<TypeParam1 : copy + drop, phantom TypeParam2>{...}`
data TypeParameter
  = TypeParameter
  { typeParameterIsPhantom :: Bool,
    typeIdentifier :: Identifier, -- Not using Type since here we have just an identifier
    typeConstraints :: [Ability]
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A function parameter, consisting in an identifier and its type
data Parameter
  = Parameter
  { parameterIdentifier :: Identifier,
    parameterType :: Type,
    parameterUUID :: Maybe AnnotatedUUID
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- | A top level constant
--
-- Example: `const MY_CONSTANT: u64 = 3;`
data Constant
  = Constant
  { constantIdentifier :: Identifier,
    constantType :: Type,
    constantExpression :: Expr,
    constantUUID :: Maybe AnnotatedUUID
  }
  deriving (Eq, Show, Read, Data, Typeable)

-- | Represents any expression.
--
-- Assignments are considered expressions, but not bindings
--
-- Control flow constructs such as if-then-else and loops are considered expressions
--
-- Also other control flow keywords such as return, abort, break and continue are considered expressions
--
-- A chain of expressions enclosed by braces {...} are called a Sequence. See related type definition
data Expr
  = BinaryOpExprExpr BinaryOpExpr -- e1 <op> e2
  | AssignmentExpr Assignment -- e1 = e2
  | UnaryOpExpr UnaryExpr -- <op> e1
  | DotOrIndexChainExpr DotOrIndexChain -- e1.a.b
  | ValueLiteral ValueLiteral -- 42
  | CommaExpr [Expr] -- (e1, .., en)
  | TypedExprTerm TypedExpr -- (e1 : t1)
  | CastingTerm Casting -- (e1 as t1)
  | NamedStructExprExpr NamedStructExpr -- MyStruct{..}
  | PositionalStructExprOrFunctionCallExpr PositionalStructExprOrFunctionCall -- Foo(..)
  | FunctionBangCallExpr FunctionBangCall -- assert!(..)
  | NameAccessChainExpr NameAccessChain -- myVariable
  | SequenceExpr Sequence -- { e1; e2; let ..; e3 }
  | IfThenElseTerm IfThenElse
  | WhileTerm While
  | Loop Expr
  | Return (Maybe Expr)
  | Abort Expr
  | Break
  | Continue
  | IntermediateExprExpr IntermediateExpr
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | Binary operators involve two expressions
data BinaryOpExpr
  = Implies Expr Expr -- e1 ==> e2, spec only
  | Or Expr Expr
  | And Expr Expr
  | Eq Expr Expr
  | Neq Expr Expr
  | Lt Expr Expr
  | Gt Expr Expr
  | Leq Expr Expr
  | Geq Expr Expr
  | BitwiseOr Expr Expr
  | BitwiseXor Expr Expr
  | BitwiseAnd Expr Expr
  | ShiftLeft Expr Expr
  | ShiftRight Expr Expr
  | Add Expr Expr
  | Sub Expr Expr
  | Mult Expr Expr
  | Div Expr Expr
  | Mod Expr Expr
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | An assignment is considered an expression. It is composed by `left_part = right_part`, both expressions
data Assignment
  = Assignment
  { assignmentLeft :: Expr,
    assignmentRight :: Expr
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A unary expression involves a single expression or identifier
--
-- References and dereferences are considered unary expressions
data UnaryExpr
  = Negation Expr
  | MutableReference Expr
  | ImmutableReference Expr
  | Dereference Expr
  | MoveExpr Identifier
  | CopyExpr Identifier
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A dot chain is a serie of accesses via dot notation
--
-- Example `my_obj.inner.a`
--
-- Note: The data type name includes index chains, but they are present only in the Move specification language
data DotOrIndexChain
  = DotAccess
  { dotAccessLeft :: Expr,
    dotAccessRight :: Identifier
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A while construct
data While
  = While
  { whileCondition :: Expr,
    whileExpr :: Expr
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | If-then-else construct, with else branch optional
data IfThenElse
  = IfThenElse
  { ifThenElseCondition :: Expr,
    ifThenElseIfBranch :: Expr,
    ifThenElseElseBranch :: Maybe Expr
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A casting is composed by an expression and the target type
data Casting
  = Casting
  { castingExpr :: Expr,
    castingType :: Type
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A typed expression TODO: unsure when it is used
data TypedExpr
  = TypedExpr
  { typedExpr :: Expr,
    typedExprType :: Type
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A literal value can either be an address, a boolean or a numeric value
data ValueLiteral
  = Address Address
  | Boolean Bool
  | Numerical Numerical
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | An address can either be named (string name) or numerical
data Address
  = NamedAddress Identifier
  | NumericalAddress Numerical
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A integer value
data Numerical
  = LiteralIntDec Int
  | LiteralIntHex String
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A literal named struct, used as expression
--
-- Example: `MyStruct<...>{a: 12, b: 24}`
data NamedStructExpr
  = NamedStructExpr
  { nseNameAccessChain :: NameAccessChain,
    nseTypeArgs :: [Type],
    nseFields :: [NamedStructExprField]
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A field of a named struct is composed by an identifier (the label of the struct), and the related expression.
--
-- If the expression is the same identifier of the label, it can be omitted as a suger syntax
--
-- Example: `...{a: 12 + 3, b}`
data NamedStructExprField
  = NamedStructExprField
  { nsefIdentifier :: Identifier,
    nsefExpr :: Maybe Expr
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A name access chain is an access to a variable, struct or function that might be declared on the current module or another one
--
-- Examples: `my_local_variable`, `friendModule::my_struct`, `moduleAddress::moduleIdentifier::my_function`
data NameAccessChain
  = LocalNameAccessChain Identifier
  | AliasedNameAccessChain Identifier Identifier
  | UnaliasedNameAccessChain Address Identifier Identifier
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | The following can either be a function call or a positional struct used as an expression.
--
-- It's not possible to distinguish a positional struct wrt a function call just by parsing.
--
-- Example: `let a = GuessWhoAmI(42, "unknown");`
data PositionalStructExprOrFunctionCall
  = PositionalStructExprOrFunctionCall
  { pseofcNameAccessChain :: NameAccessChain,
    pseofcTypeArgs :: [Type],
    pseofcFields :: [Expr]
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A function call with a bang! before the left parenthesis. Used by `assert!()`
data FunctionBangCall
  = FunctionBangCall
  { fbcNameAccessChain :: NameAccessChain,
    fbcFields :: [Expr]
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A Sequence starts and ends with braces {...} and it's a serie of use declarations separated by ';',
-- followed by a serie of expressions or bindings separated by ';',
-- and an optional final expression without ';'
--
-- Example: `{ use ...; use ...; let a = 12; a = 23; a + 1 }`
data Sequence
  = Sequence
  { sequenceUses :: [Use],
    sequenceItems :: [SequenceItem],
    sequenceEndExpr :: Maybe Expr
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A sequence item can either be an expression or a binding. Always ends with a ';'
--
-- Examples: `let a: u64 = 12;`, `a + 2;`
data SequenceItem
  = SequenceItemExpr Expr
  | SequenceItemBindExpr Bindings
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A let can bind a single variable or multiple ones via tuple notation
--
-- Example: `let (a, b): (u64, bool) = (12, true);`
data Bindings
  = Bindings
  { bindings :: Binded,
    bindingsBindType :: Maybe Type,
    bindingsBindExpr :: Maybe Expr
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A binding can either be a single bind, or multiple
--
-- Note that multiple bindings also include the case of a one-element tuple
--
-- Example of single bind: `let x = ...`
--
-- Example of multiple binds: `let (x) = (...)`, `let (a, b) = (...)`
data Binded = BindedSingle Bind | BindedTuple [Bind]
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A single binding (left side of the '=').
--
-- It can either bind an identifier, or perform pattern matching to bind labels of a struct.
--
-- Examples: `let a = 12`, `let MyStruct(a, b) = ...`
data Bind
  = BindIdentifier Identifier (Maybe AnnotatedUUID)
  | BindNamedStruct BindedNamedStruct
  | BindPositionalStruct BindedPositionalStruct
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A bind consisting in a pattern matching with a named struct
--
-- This binding can specify a partial pattern via '..'
--
-- Example: `let MyStruct<...>{a: my_a, b, ..} = ...`
data BindedNamedStruct
  = BindedNamedStruct
  { bnsNameAccessChain :: NameAccessChain,
    bnsTypeArgs :: [Type],
    bnsFields :: BindedFields
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A bind consisting in a pattern matching with a positional struct
--
-- This binding can specify a partial pattern via '..'
--
-- Example: `let MyStruct<...>(a, b, ..) = ...`
data BindedPositionalStruct
  = BindedPositionalStruct
  { bpsNameAccessChain :: NameAccessChain,
    bpsTypeArgs :: [Type],
    bpsFields :: BindedFields
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | Fields in a binding via pattern match, either named or positional struct
--
-- Additionally, a partial pattern can be used to skip fields
data BindedFields
  = BindedFields
  { hasPartialPattern :: Bool,
    bindedFields :: [BindedField]
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- | A single field that is being binded via pattern matching
--
-- Optionally, it can have an inner bind to it
--
-- Examples: `let ...{...a: {...inner: inner_a}} = ...`, `let ...{b} = ...`
data BindedField
  = BindedField
  { bindFieldIdentifier :: Identifier,
    bindFieldInnerBind :: Maybe Bind,
    bindedFieldUUID :: Maybe AnnotatedUUID
  }
  deriving (Eq, Show, Read, Data, Typeable, Ord)

type AnnotatedUUID = Int

-- |
-- Nodes used as intermediate representations for some expressions
data IntermediateExpr
  = -- | Any `&[mut] a[.b.c]`
    -- Fields are tracked by their index when considering the struct as a tuple
    -- There is no need to track the whole name access chain since references can be done only on local names
    IntermediateReferenceLocalState Identifier [Int] Type
  | -- | Any `*a` on the right side
    IntermediateGetDereferenceLocalState Expr Type
  | -- | Either `*a = ...` or `a.b[.c] = ...` acting as a syntactic sugar
    -- Fields are tracked by their index when considering the struct as a tuple
    -- There is no need to track the whole name access chain since references can be done only on local names
    IntermediatePutDereferenceLocalState Identifier Expr [Int]
  | -- | Any `a[.b.c]` where `a` is in the local state
    -- Only the first identifier has to be actually retrieved,
    -- The others are dot accesses
    IntermediateGetLocalState Identifier Type
  | -- | Any `a[.b.c] = ...` that is also not a syntactic sugar for references
    -- There is no need to track the whole name access chain since references can be done only on local names
    IntermediatePutLocalState Identifier Expr [Int]
  | -- | Any `let a = ...` where `a` has to be inserted in the local state
    IntermediatePostLocalState Identifier (Maybe Expr)
  | -- | Represents pushing a new local scope on top of the existing ones
    IntermediatePushScope Identifier
  | -- | Represents popping the local scope from the existing ones
    IntermediatePopScope Identifier
  | -- | Represents a `borrow_global_mut<T>(address)`
    --
    -- Includes the type of `T` both as type for downcasting and (runtime) type witness
    IntermediateBorrowGlobalMut Expr Type IntermediateTypeWitnessExpr
  | -- | Represents a `borrow_global<T>(address)`
    --
    -- Includes the type of `T` both as type for downcasting and (runtime) type witness
    IntermediateBorrowGlobal Expr Type IntermediateTypeWitnessExpr
  | -- | Represents a `exists<T>(address)`, also available in MSL
    --
    -- Includes the type of `T` both as type for downcasting and (runtime) type witness
    IntermediateExists Expr Type IntermediateTypeWitnessExpr
  | -- | Represents a `move_to<T>(&signer, T)`
    --
    -- Includes the type of `T` both as type for downcasting and (runtime) type witness
    IntermediateMoveTo Expr Expr Type IntermediateTypeWitnessExpr
  | -- | Represents a `move_from<T>(address)`
    --
    -- Includes the type of `T` both as type for downcasting and (runtime) type witness
    IntermediateMoveFrom Expr Type IntermediateTypeWitnessExpr
  | -- | Represents the expression holding a type witness
    IntermediateTypeWitnessExprExpr IntermediateTypeWitnessExpr
  | -- | An intermediate node that is used only when converting an assignment into let binding
    -- It should never be encountered outside the `rewriteAssignments` function since has no actual
    -- meaning other than convenience when performing the rewrite
    --
    -- Each of the intermediate expression must be a PUT on the state (either IntermediatePutLocalState or IntermediatePutDereferenceLocalState)
    -- Multiple intermediate expressions can be passed, used to chain them in a single binding
    IntermediateScopeBinding [IntermediateExpr]
  | -- | Represents extending a reference via
    -- `& r.b[.c]` where `r` is already a reference
    -- Note that it is possible to extend more than one field since only `r` needs to be a reference
    IntermediateReferenceExtension Expr [Int] Type
  | -- | Represents an invocation of `as_data(expr)` in Aiken
    -- Used to solve problems when performing casting
    IntermediateAsData Expr
  | -- | Represents an anonymous function with no parameters. Used to handle assert! calls
    IntermediateAnonymousFunction Expr
  | -- | Represents a `global<T>(address) in MSL. Handled similarly to the IntermediateMoveFrom
    --
    -- Includes the type of `T` both as type for downcasting and (runtime) type witness
    IntermediateMSLGlobal Expr Type IntermediateTypeWitnessExpr
  | -- | Represents `old(e)` in MSL
    --
    -- Includes the type `T` for downcasting, but there is no need for the type witness
    IntermediateMSLOld Expr Type
  deriving (Eq, Show, Read, Data, Typeable, Ord)

-- |
-- Represents the expression holding a type witness
--
-- The constructor is either a name of a type (eg u64, MyCoin) with optionally type arguments (recursively),
-- or a type witness (eg T), that must not have any type arguments,
-- meaning that a witnessed type either is a type parameter itself such as `T`, or is a name with optional type arguments,
-- such as `MyType<T>`.
--
-- Types as `MyType<&u64>`, `MyType<(u64, u64)>` or `T<MyType>` are forbidden
--
-- To distinguish the two cases, two variant instances have been defined
--
-- In the final code, the type witness has to be translated as a variable name, while the other as a string value
data IntermediateTypeWitnessExpr
  = IntermediateTypeWithnessC NameAccessChain [IntermediateTypeWitnessExpr]
  | IntermediateTypeWitnessIdent Identifier
  deriving (Eq, Show, Read, Data, Typeable, Ord)
