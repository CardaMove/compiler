# AGENTS.md

This file gives AI coding agents project-specific instructions for working in this repository.

## Project Purpose

- CardaMove is a Haskell proof-of-concept transpiler from Move to Aiken (on-chain) and, work in progress, to TypeScript + MeshJS (off-chain).
- The core flow is: parse Move source -> apply AST translations -> generate Aiken output (and, off-chain, apply `alphaConvert` -> generate TypeScript output).
- The off-chain design, layout and progress live in `doc/offchain.md`. Off-chain work is currently suspended.
- In progress: a new on-chain mode that compiles MSL (Move Specification Language) specs into the validator, meant to become the default; the current code translation stays as the "Move runtime" mode. The flag `--onchain-mode msl|move` selects it (default `move` for now; `msl` runs the MSL passes written so far, then fails). Design and progress live in `doc/msl.md`. The semantics and compilation choices are decided in the PhD folder (`C:\Users\rover\Documents\Universita\PhD`), which is the authority; deviations need the user's approval.

## Repository Map

- `lib/Move/`: Move language frontend and transformation pipeline.
- `lib/Move/Lexer.x`: Alex lexer source.
- `lib/Move/Parser.y`: Happy parser grammar source.
- `lib/Move/Lexer.hs` and `lib/Move/Parser.hs`: generated files.
- `lib/Move/Transpiler.hs`: ordered translation pipelines: `moveTranspiler` (Move runtime chain, shared by the Move runtime on-chain mode and the off-chain target), the off-chain-only tail `offchainTranspiler` (`alphaConvert`), and `mslTranspiler` (MSL on-chain mode: `annotateSpecBlocks`, `stripMoveFunctions`, `inlineSpecSchemas`, `annotateBindingsWithUUID`, `translateTParamsInSpecs`, `rewriteMSLBuiltinsAsIR`, `translatePolymorphismInSpecs`, `rewriteImplications`, `postProcessRootsMSL`, then `convertSpecsToIR`, then it fails until implemented).
- `lib/Move/TranslationsMSL/`: AST passes used only by the MSL on-chain mode (`PreProcessingMSL.hs`: `annotateSpecBlocks`, which fills the `SpecBTFAnnotations` of function spec blocks with their target function's type parameters and parameters; it must run before any traversal; `stripMoveFunctions`, which then removes every function declaration, the use members importing functions of the project's modules, and the imports of library modules no remaining top level references; `SpecInlining.hs`: `inlineSpecSchemas`, which replaces each `include` with the members of the included schema and then removes the schemas, design in `doc/schema_inlining.md`; `TypeWitnessMSL.hs`: `translateTParamsInSpecs`, the MSL type witness pass, which adds a `tw_` witness parameter per type parameter to each function spec and a witness argument per type argument to each call; `MSLUtils.hs`: `rewriteMSLBuiltinsAsIR`, which, after the type witness pass and before polymorphism, rewrites the calls of the MSL built-ins in the specs (`modifies` included) as IR nodes: `global` → `IntermediateMSLGlobal`, `exists` → `IntermediateExists`, `old` → `IntermediateMSLOld` (no witness), and desugars `publish` / `remove` into `old`, `exists`, `global` and boolean operators; `PolymorphismMSL.hs`: `translatePolymorphismInSpecs`, the MSL polymorphism pass, which downcasts every `IntermediateMSLGlobal` from `Data` (not in `modifies`) and replaces the spec type parameters with `IntermediateTypeData`; `Implications.hs`: `rewriteImplications`, run after polymorphism, which rewrites each `p ==> q` in the spec blocks as `!(p) || q`, parenthesising the premise with `parenthesise` (`Translations/Utils.hs`) unless already parenthesised; `inlineSpecSchemas` parenthesises the premises it copies the same way; `PostProcessingMSL.hs`: `postProcessRootsMSL`, run after `rewriteImplications` on scripts and modules, which handles the Aiken quirks before the conversion to IR: names fully qualified (own-module names stay local), `std::signer::address_of` → `utils::signer_utils::address_of_IR`, `aptos_framework::coin` → `utils::coin_utils`, named addresses resolved, module identifiers and addresses lowercased, type witness chains reduced to the bare struct name, every `use` replaced by one member-less module import per referenced module (no fixed utils imports); `NameResolution.hs`: the syntactic name resolution (`resolveName`, `qualifyFor`) shared by `inlineSpecSchemas` and `postProcessRootsMSL`; `IRConversion.hs`: `convertSpecsToIR`, the conversion to IR specification language, run after `postProcessRootsMSL`, which converts every script and module into an `IRRoot`: a script `script_<i>` with its specs, a module `module_<address>_<module>` with its named and positional structs (its specs skipped); every module import (library modules included) becomes a root import, and every qualified chain `A::m::x` becomes `module_A_m.x` in expressions and types; each script spec gets the type parameters of its target function (from its `SpecBTFAnnotations`, already renamed `tw_<snake>`), the states `s_i`, `s_f : IntermediateTypeState`, its lets and its `ensures` / `aborts_if` compiled with the state pair of the PhD notes, `global` / `exists` becoming `global_IR(a, tw, s)` / `exists_IR(a, tw, s)` calls, and `aptos_framework::timestamp::spec_now_seconds()` getting the state as its argument).
- `lib/IRSpecificationLang/IR_AST.hs`: AST of the IR specification language, the target of the MSL mode (`IRRoot` with its imports, named and positional structs and specifications, `IRSpecification`, ...); for now it reuses `Expr` and `Type` of the Move AST.
- `lib/Move/Translations/`: AST-to-AST transformation passes and shared traversal/type helpers.
- `lib/Aiken/`: on-chain code generation (`AikenGenerator.hs`, `ValidatorGenerator.hs`).
- `lib/TypeScript/`: off-chain code generation (`TypeScriptGenerator.hs`, `EntryPointGenerator.hs`), currently a skeleton (see `doc/offchain.md`).
- `resources/aiken_template/`: Aiken project template copied into `aiken_out/`; `lib/utils/` is the vendored Aiken runtime library.
- `resources/typescript_template/`: npm project template copied into `ts_out/`; `src/lib/` is the vendored TypeScript port of the runtime library (with its Vitest tests and parity fixtures).
- `resources/runtime-libs.lock.json` and `scripts/sync-runtime-libs.js`: provenance and sync/drift check of the vendored libraries (source of truth: the rosetta-redo repository).
- `src/Main.hs`: CLI entrypoint (`--onchain-only` / `--offchain-only`, default both; `--onchain-mode msl|move`, default `move`, ignored with `--offchain-only`).
- `test/`: Hspec test suite and fixture files.
- `doc/offchain.md`: off-chain design, layout and progress.
- `doc/msl.md`: MSL compilation design, Bet divergences from rosetta-redo, approved deviations from the PhD notes, and progress.
- `doc/schema_inlining.md`: design of the spec schema inlining pass (MSL mode).
- `doc/known-bugs.md`: confirmed bugs not fixed yet.

## Translation Modules Purpose

Inside `lib/Move/Translations/`, the active Haskell modules have the following responsibilities:

- `AlphaConversion.hs`: renames colliding local bindings within the same scope (appending `_i` with a traversal-wide counter) and updates their references; bindings shadowed in nested scopes and local-scope entries are left untouched. Not part of the shared `moveTranspiler` pipeline: it is the off-chain-only final pass (TypeScript cannot rebind variables in the same scope) and must run after `postProcessRoot`.
- `Loops.hs`: rewrites `loop` into `while(true)` and lifts while loops into recursive helper functions, including break/continue flag handling and free-variable reference threading.
- `Polymorphism.hs`: removes parametric polymorphism for code generation by inserting upcasts/downcasts and replacing type parameters with an intermediate `Data`-like representation. Its helpers `insertCasting`, `castExpr` and `rewriteTypeAsData` are exported and reused by the MSL pass `translatePolymorphismInSpecs`.
- `PostProcessing.hs`: final AST cleanup before generation; injects required utils imports and resolves named addresses to numerical ones (except the utils address). Its helpers `resolveNamedAddress`, `normalizeModule`, `normalizeUnaliasedNameAccessChain`, `lowercaseAddress`, `lowercaseIdentifier` are exported and reused by the MSL pass `postProcessRootsMSL`.
- `SpecBlocks.hs`: first pass of the Move runtime pipeline (`moveTranspiler`); drops the MSL spec blocks and the `use` declarations / members referenced only by them, so that spec-annotated sources compile as plain Move.
- `Scopes.hs`: rewrites mutation/reference semantics into explicit CPS/local-scope operations, including assignment lowering, borrow/deref rewrites, and local-state insertion.
- `TraversalUtils.hs`: provides post-order traversals with scope threading for expressions, bindings, sequences, spec block members (MSL), and full roots (spec schemas are added to the module and imported scopes as `IntermediateTypeSpecSchema`); used by translation passes to apply scoped rewrites. `traverseRootPostOrder` sees the Move runtime library stubs (`moveStdLibScope`, `moveStdLibModules`); `traverseRootPostOrderMSL`, used by the MSL passes, sees the spec built-ins and non-CPS library stubs (`mslStdLibScope`, `mslStdLibModules`).
- `TypeWitness.hs`: rewrites generic type parameters into explicit runtime type-witness parameters/arguments and normalizes type-parameter identifiers for Aiken compatibility. Its helpers (`mapTArgToFArg`, `rewriteFunctionCalls`, `mapTParamToFParam`, `helperTrTypes`, `assertRenamed`, `toSnake`) are exported and reused by the MSL pass `translateTParamsInSpecs`.
- `Utils.hs`: shared translation utilities for scopes, UUID annotation, type inference, helper iterators across roots, common primitive/intermediate types, `parenthesise` (wraps an expression in `CommaExpr [_]` unless already parenthesised; used by the MSL passes, since the Aiken generator adds no parentheses) and `parenthesiseCompound` (the same, only for binary operations, negations and `if`s; used by `inlineSpecSchemas` and `convertSpecsToIR`), and `stringifyAddress` (an address as written in generated names: module folders of `src/Main.hs`, IR root identifiers).

Notes:

- Files ending with `.__hs` in this folder are inactive/parked and are not part of the normal build.

## Build And Test

- Primary commands:
  - `stack build`
  - `stack test`
- Running the compiler: the CLI requires the path to a Move project's `Move.toml`, so use `stack exec` (as in `README.md`) instead of `stack run`:
  - `stack exec cardamove-cli -- "path\to\Move.toml"`
  - `stack exec cardamove-cli -- --help`
- VS Code tasks available:
  - `haskell build`
  - `haskell clean & build`
  - `haskell test`
  - `haskell watch`
- Off-chain (needs Node.js + npm), from `resources/typescript_template/` or a generated `ts_out/`: `npm install`, `npm test`, `npm run typecheck`.
- Vendored runtime libraries: `make check-libs` (drift check), `make sync-libs` (re-vendor from `../rosetta-redo` or `$ROSETTA_REDO`).
- CI expectation: repository should pass both `stack build` and `stack test`.

## Parser/Lexer Workflow

- Treat `Parser.y` and `Lexer.x` as source of truth.
- Do not hand-edit generated parser/lexer outputs unless explicitly requested.
- If grammar or tokenization changes are needed:
  - Update `lib/Move/Token.hs` consistently with lexer/parser tokens.
  - Update `lib/Move/Lexer.x` and/or `lib/Move/Parser.y`.
  - Regenerate via `stack build` (preferred), or manually:
    - `alex lib/Move/Lexer.x`
    - `happy lib/Move/Parser.y -i -p -a -d`
  - Run tests after regeneration.

## Transpilation Pipeline Rules

- Preserve semantic ordering in `lib/Move/Transpiler.hs` unless a task explicitly requires reordering.
- The UUID/state threading across translation passes is intentional; avoid resetting or skipping state values.
- ~~Keep post-processing (`postProcessRoot`) at the end of the pipeline.~~ **Deprecated.** `postProcessRoot` ends the *shared* pipeline (`moveTranspiler`); target-specific passes run after it. In particular, the off-chain `alphaConvert` must run after `postProcessRoot` for transpilation to be correct.

## Test Conventions

- Framework: Hspec.
- Many tests compare exact AST structures or golden-style fixture outputs.
- Fixtures live under `test/**/files/`; preserve naming conventions like `*Spec_N.move` and `*Spec_N.txt`.
- When changing parser, lexer, or translations, add/update focused tests in matching spec modules.

## Editing Guidelines For Agents

- Prefer minimal, localized patches over broad refactors.
- Keep module exports explicit and consistent with current style.
- Follow existing formatting conventions in touched files.
- Avoid introducing new dependencies unless required by the task.
- Do not alter unrelated files in the same change.
- Always add a brief 2-3 line description comment to each function created by the agent.
- Keep documentation in sync: every change to code, commands, layout or behaviour must update the affected docs in the same change (`CLAUDE.md`, `AGENTS.md`, `README.md` when user-facing, `doc/offchain.md` and `doc/msl.md` including their Progress tables, and doc comments in code). When finishing, state which docs were updated, or that none needed changes.

## Common Pitfalls

- Never edit the vendored runtime libraries (`resources/aiken_template/lib/utils/`, `resources/typescript_template/src/lib/`): change them in rosetta-redo, then run `make sync-libs`.
- Never modify the PhD folder (`C:\Users\rover\Documents\Universita\PhD`) unless the user explicitly allows it. Its decisions bind the MSL compilation; any deviation must be shown to the user, approved, and recorded in `doc/msl.md`.
- **MSL work: unexpected problems need approval.** If a problem the user has not anticipated (judge by whether the user wrote about it in the request, the docs or the PhD notes) calls for a major change (a workaround, a duplicated fixture, a change to the plan or to the scope of a step), stop, report the problem and the proposed change, and wait for the user's explicit approval before making it. Example: the parser could not load the spec-annotated `test/Bet/`, and the spec-less copy `test/BetNoSpec/` was created without asking first; it should have been proposed.
- The full spec-annotated Bet contract lives in `../rosetta-redo/move/`; `test/Bet/` is a copy that may diverge slightly, and divergences are listed in `doc/msl.md`. The Move runtime pipeline ignores its spec blocks (`SpecBlocks.hs`), so the tests and the CLI run on `test/Bet/` directly.

- `lib/Move/Parser.hs` is generated and very large; edit `Parser.y` instead.
- Whitespace-sensitive `<` token behavior is intentional (`TokenOperatorWhiteLt`).
- `>>` handling in type arguments has special parser constraints; preserve existing approach unless intentionally redesigned.
- The MSL words (`spec`, `schema`, `include`, `pragma`, `ensures`, `aborts_if`, `modifies`, `post`) are reserved keywords of this lexer, unlike the Move compiler where only `spec` is reserved: they cannot be used as identifiers.
