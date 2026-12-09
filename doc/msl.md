# Compiling MSL specs into the validator

Status: **in progress.** The spec-annotated Bet contract is in `test/Bet/`, the parser reads the MSL subset, the Move runtime mode ignores the spec blocks, and `--onchain-mode msl|move` selects the on-chain mode (`msl` runs the first MSL passes, then fails). See [Progress](#progress).

## Goal

Until now the compiler translates Move **code** into an Aiken validator. The validator re-executes the selected entry function on the input state (CPS emulation of Move, via `resources/aiken_template/lib/utils/`) and compares the result with the transaction outputs.

The new goal is to compile the **Move Specification Language (MSL)** specs of the entry functions into the validator instead. In this mode the validator is a boolean predicate over the encodings of the environment and of the initial and final states, `(enc ρ, enc S_i, enc S_f)`, and its correctness is the subject of a formal proof (see [Authority](#authority-the-phd-folder)).

There will be two on-chain compilation modes:

| Mode | What is compiled | Status |
|---|---|---|
| **MSL** (default once implemented) | the `spec` blocks of the script entry functions | to be implemented, gradually; `--onchain-mode msl` fails for now |
| **Move runtime** (legacy; current default) | the Move code, as today | implemented; must keep working |

The CLI flag `--onchain-mode msl|move` selects the mode (step 3, 2026-11-16). **The default is `move` for now** (user, 2026-11-16), so that the CLI keeps producing a working validator while the MSL mode is not implemented; it will switch to `msl` later. The off-chain target is not affected by the flag, which is ignored with `--offchain-only`.

Dispatch (`src/Main.hs`): `moveTranspiler` (the former `transpiler`, renamed to tell it apart from the MSL chain) feeds the Move runtime on-chain mode and the off-chain target, and runs at most once. In MSL mode the on-chain side calls `mslTranspiler` (`lib/Move/Transpiler.hs`), which runs the MSL passes written so far (`annotateSpecBlocks`, `stripMoveFunctions`, `inlineSpecSchemas`, `annotateBindingsWithUUID`, `translateTParamsInSpecs`, `rewriteMSLBuiltinsAsIR`) and then **fails** with "not implemented yet". Its signature (same as `moveTranspiler`) and the fact that its result goes to `writeOnchain` are placeholders until step 7 (validator generation).

**What stays the same:** the validator prelude (input/output assets, input/output state, timestamp), the `Redeemer` type built from the script entry functions' parameters, and the `when redeemer is` pattern match (`lib/Aiken/ValidatorGenerator.hs`). **What changes** is what each branch does after the match: in MSL mode it evaluates the compiled spec instead of running the transpiled function and comparing states.

MSL support is added **gradually**: first a very small subset (the user will specify it in a dedicated step), then more constructs. Work is centred on the Bet example, but the compiler must stay agnostic of the contract.

## Authority: the PhD folder

`C:\Users\rover\Documents\Universita\PhD` holds the reasoning about the formal proof and the compilation choices. Read its `CLAUDE.md` first; it points to `suggestions.md` (the assessment) and `proof_variant_2.md` (**the proof** and the record of decisions; `proof_variant_1.md` is outdated). The LaTeX write-up of the proof is `latex/proof_variant_2.tex` (from 2026-11-26); its undecided points are red "OPEN" boxes, listed in its last section, and its decisions are numbered D1–D11.

- **It is the authority.** This repository follows the semantics and compilation choices decided there.
- **Implementation details may deviate slightly, but every deviation must be shown to the user and approved** before it is implemented. Approved deviations are recorded in [Deviations](#deviations-approved).
- **It is read-only.** Never modify anything in the PhD folder unless the user explicitly allows it.
- What the PhD notes mark as open or "under analysis" is open here too. Do not decide it in this repository. At the time of writing (checked 2026-11-30) that includes:
  - **how the clauses of a spec combine** (`assemble`). `suggestions.md` proposes `compile_spec := compile(assemble(spec))` with `Φ = ¬(a₁ ∨ … ∨ aₘ) ∧ e₁ ∧ … ∧ eₖ ∧ frame`, which agrees with D7 below (each `aborts_if` contributes `¬aᵢ`, all joined by AND), but `proof_variant_2.md` and the LaTeX draft still mark the combination as open;
  - **coins** (`suggestions.md`, "Type witnesses: questions to answer", Q4): whether `enc` maps the library's `__COIN__Coin<…>` keys to `global<CoinStore<CoinType>>`, with the witness selecting the Cardano asset; this decides how `S_f` gets the output assets (see [Validator](#validator));
  - the other type-witness questions there: Q1 (does a junk witness in the redeemer need a `wf`?), Q3 (do the spec and code validators share the same Redeemer and witness layout?), Q5 (one theorem `∀θ` over every instantiation?); how generics enter the proof is not covered yet;
  - **D5'**: which Move constructs are in the expression subset (field access, struct packing, tuples, `if`/`else`, casts, `let … in`; the draft covers literals, variables, operators including `==>`, library calls and the built-ins). The Bet specs use field access (`.coin.value`), so the proof does not cover Bet yet; this does not block the implementation;
  - **D11**: the notation for the state argument of the target primitives (paper only);
  - junk on states: a canonical `Data` form for `wf`, or lookup-based state comparison (left to the implementation).

Main points decided there that the implementation must respect (summary; the PhD notes are authoritative):

- Theorem (TH_1): `∀Γ φ ρ S_i S_f. Γ ⊢ φ : pred ∧ ρ ⊨ Γ ⇒ (⟦φ⟧_S(ρ,S_i,S_f) ⇔ ⟦compile φ⟧_T(enc ρ, enc S_i, enc S_f))`, with the lemma (L_exp) for expressions. Predicates (`ensures`, `aborts_if`, ...) are distinct from expressions.
- **Proof grammar:** `msl_grammar.tex` in the PhD folder (2026-11-20). It differs slightly from the compiler's grammar (the comment in `lib/Move/AST.hs`) for technical reasons: built-ins recognised by name, `include` / `modifies` taking any expression, pragmas parsed and dropped. The project's MSL subset is what the parser accepts minus pragmas; `requires`, quantifiers, invariants and `aborts_with` are out of scope (user, 2026-11-16).
- `compile` keeps variable names. ρ is the source environment: the function parameters and every `let` / `let post` binding, with no pre/post distinction and **no `result`** (script functions return nothing). The target environment is `enc ρ := λx. enc(ρ(x))`, **extended** by the compilation rule of each spec with one type witness per type parameter and with the signers extracted from the redeemer (user, 2026-11-26).
- `let` and `let post` are one binder in one environment, but the bound value follows the form (2026-11-16): `let x = e` binds `⟦e⟧_S(ρ,S_i,S_i)` (that is, `⟦old(e)⟧_S`), `let post x = e` binds `⟦e⟧_S(ρ,S_i,S_f)`. The compiler may rewrite `let x = e` into `let post x = old(e)` and keep a single binder.
- `⟦old(e)⟧_S(ρ,S_i,S_f) := ⟦e⟧_S(ρ,S_i,S_i)`.
- States (2026-11-26): source `State = Address × ResourceType → ResourceValue` (global storage, modules ignored), target `State = Address → ResourceType → ResourceValue` (curried); `enc(S) := λa. λt. enc?(S(a,t))`, with `enc?` lifting `enc` to options (a missing resource is `None`), which gives the `global` / `exists` cases. Junk: `wf` needs a canonical `Data` form, or the validator compares states by lookup, never by structural equality.
- `publish<T>(a, v)` and `remove<T>(a)` (used by the Bet specs) are **syntactic sugar**, desugared by the compiler; they are not in the proof grammar (user, 2026-11-26).
- `include` is expanded **by substitution before compilation** (as the Move Prover does), so schema variables never reach ρ: see [schema_inlining.md](schema_inlining.md).
- Junk: the validator is guarded by `wf(T_i) ∧ wf(T_f)`, where `wf` is exactly the image of `enc`.
- Frames: **only `modifies` is used.** The compiler keeps `perm(T)` (permitted addresses per resource type, initially ∅ for every type, address expressions evaluated in the pre-state) and checks `∀T ∀a ∉ perm(T). S_f[T][a] = S_i[T][a]` (a missing resource counts as a value). This is a compiler rule, stricter than MSL.
- Generics are handled with **type witnesses** (an extra Redeemer parameter), as the compiler already does.
- Partial expressions (`x / 0`, out-of-range index, `global` of a missing resource) and integer overflow are ignored for now (D6).
- Decisions D1–D10 on the LaTeX draft (user, 2026-11-26 and 2026-11-27; `proof_variant_2.md`, last sections):
  - **D1:** the target is an abstract language close to Aiken, free to diverge in some types, expressions or rules; no formal proof towards Aiken itself.
  - **D2 (encoding of values):** integers (`u8`…`u256`) → `Int`, `bool` → `Bool`, `address` → `Address` and `signer` → `Signer` (custom target types), structs → **constructors (not `Data`)**, tuples stay tuples, `unit` → `()`. The runtime library stores states as `Data`: the gap between the abstract target state and its concrete `Data` form is the junk point above. If the implementation has to depart from D2, that is a deviation to approve.
  - **D3:** a compiled expression reads the state selected by a **state index** `s ∈ {i, f}`, starting at `f` and set to `i` when compiling inside `old`.
  - **D4 / D10:** the target has state primitives resembling MSL's, `global_T⟨τ̂⟩(st, t_w, t)` and `exists_T(st, t_w, t)` (arguments: state, type witness, address). Resource types are encoded as **type-witness strings** (`IntermediateTypeWitnessType` in `AST.hs`); the witness is a **runtime value** (type `Witness`), and `global_T` keeps the returned value's type `τ̂` as a type parameter. For a non-closed type the witness contains one variable per type parameter, holding that parameter's witness.
  - **D5:** built-ins and `==>` may occur anywhere in an expression, and the address argument of `global` / `exists` is an expression; `modifies` admits only `global`.
  - **D7:** `aborts_if e` tests **not e** (an accepted transaction did not abort), with `e` evaluated in the pre-state; `modifies` is left outside (TH_1) (frame rule above, probably a separate theorem).
  - **D8:** no function calls except library functions such as `std::signer::address_of`, assumed to have a target counterpart with the same behaviour (consistent with `stripMoveFunctions`).
  - **D9:** predicates mean `Bool` (not `Prop`).
  - States are typed (`⊢ S : State_S`: a stored value has the type it is stored under), a premise of (L_exp) and (TH_1).

## The Bet example: source of truth

`../rosetta-redo/move/` (`C:\Users\rover\Documents\Universita\move-project\rosetta-redo\move\`) holds the **full spec-annotated Bet contract**:

- `sources/bet/bet.move` (`BetAddr::Bet`, with `spec` blocks holding the `modifies` frames);
- `scripts/init_round.move`, `join_round.move`, `win_round.move`, `timeout_round.move` (the specs of the entry points);
- `sources/coin_proxy/coin_proxy.move` (`CoinProxy`, with the `WithdrawSchema` / `DepositSchema` schemas).

`../rosetta-redo/docs/move-spec-constructs.md` describes the MSL constructs used and their behaviour as verified on the Move Prover (frames, `include`, undefined expressions). Read it before relying on a construct's semantics.

`test/Bet/` in this repository is a **copy** of that contract (copied 2026-11-12 from rosetta-redo commit `54f4968`; no automation, re-copy by hand if it changes there). It **may diverge slightly** for implementation needs. Every divergence is listed here.

Current divergences:

- **Flat layout:** `sources/bet.move` and `sources/coin_proxy.move` instead of `sources/bet/bet.move` and `sources/coin_proxy/coin_proxy.move`, because the loader (`lib/Move/Loader/Loader.hs`) reads only the files directly inside `sources/` and `scripts/`. The four scripts are identical.
- **Explicit type arguments:** `CoinProxy::withdraw<CoinType>(..)` in `Bet::join`, and `coin::merge<CoinType>(..)` / `coin::value<CoinType>(..)` in `CoinProxy`, where rosetta-redo lets Move infer them. The compiler does not infer type arguments (`inferExprType` fails with "Inferring type arguments is currently not supported").
- **`Move.toml`:** package `Bet`, only `BetAddr = "0xBE7"` and `CoinProxyAddr = "0xC0"` (rosetta-redo: package `rosetta-aptos-redo`, `BetAddr = 0x2`, `CoinProxyAddr = 0x4`, plus the other contracts' addresses).

`test/Bet/` compiles (`aptos move compile`) and proves (`aptos move prove`: 8 verification roots, about a minute). The warnings that the opaque `CoinProxy` calls have an incomplete `modifies` frame are expected: rosetta-redo prints them too. Run both commands from `test/Bet/`.

`test/Bet/` also transpiles in the Move runtime mode (the spec blocks are dropped, see [Parser and AST](#parser-and-ast)) and the generated `aiken_out/` passes `aiken check`; `test/Move/TranspilerSpec.hs` and the manual CLI runs use it. (Until 2026-11-13 a spec-less copy, `test/BetNoSpec/`, stood in for it; it was deleted when the Move runtime mode started ignoring specs.)

## Initial analysis

These are first considerations, **not decisions**. Each point will be discussed in a dedicated step.

### Parser and AST

**Parsed subset (done, 2026-11-12).** The user defined it as a grammar comment in `lib/Move/AST.hs` (section "Below is the grammar for the MSL"); that comment is the reference. In short:

- `spec <function> { ... }` and `spec schema <Name><T..> { ... }` blocks, as top levels of scripts and modules (`TopLevelSpecBlock`).
- Members: conditions `ensures` / `aborts_if` / `modifies <Exp>;`, schema variables `<Identifier> <TypeParams>? : <Type>;`, `include <Exp>;`, `let [post] <Identifier> = <Exp>;`, and `pragma ...;`, which is parsed and **dropped** (no AST node).
- Spec expressions are ordinary expressions: `old(..)`, `global<T>(a)`, `exists<T>(a)`, `publish` / `remove` are parsed as function calls, and schemas in `include` as named struct literals. The only new operator is `==>` (`Implies` in `BinaryOpExpr`), with the lowest binary precedence and left-associative like every binary operator of the Move compiler (`a ==> b ==> c` is `(a ==> b) ==> c`).
- Conditions (`SpecCondition`) are kept distinct from expressions, as `proof_variant_2.md` does.

Decisions taken with the user while implementing it:

- `modifies` was not in the first draft of the subset but every rosetta script uses it; added as a fourth condition kind (approved 2026-11-12).
- Schema variables (`SpecVariable`) were added to the grammar comment by the user (2026-11-12), since every schema declares its parameters.
- The MSL words are **reserved keywords** of the lexer (in the Move compiler only `spec` is; the others are contextual). Simpler, and no Move code in this repository or in rosetta-redo uses them as identifiers.
- Not parsed: `assume` (dropped from the subset by the user, 2026-11-12), `requires`, quantifiers, `invariant`, spec blocks inside function bodies or loops, condition properties (`aborts_if [abort_code] ...`), `aborts_with`, `emits`, `apply`.

**Move runtime mode ignores specs (done, 2026-11-13).** The first pass of `moveTranspiler` (then named `transpiler`) is `stripSpecBlocksInRoot` (`lib/Move/Translations/SpecBlocks.hs`). It drops every spec block and, per root, the `use` declarations and use members referenced by some spec block but by no other top level. Removing the spec blocks alone is not enough: imports such as `aptos_framework::timestamp` (only `timestamp::spec_now_seconds` in the specs) or the `CoinStore` member of `aptos_framework::coin` name modules and structs the compiler's built-in library stubs do not model, and import resolution fails on them. Imports that nothing references, and those the Move code uses, are kept, so spec-less sources are unaffected. On `test/Bet/` the result equals the former spec-less copy, except `use BetAddr::Bet::{Self}` in `win_round.move` where the copy had the equivalent `use BetAddr::Bet;`. The generators still fail with an explicit error on a spec block (now unreachable) or a `==>` (only valid in specs).

### Transpilation passes

- MSL bindings are immutable and MSL has no references, so the CPS / local-scope passes (`Scopes`, probably `Loops`) are likely unnecessary in MSL mode.
- But specs reason about an initial and a final state (`S_i`, `S_f`, `old`) and an environment ρ. Their representation is decided in the PhD notes (step 4, see [Authority](#authority-the-phd-folder)).
- Likely approach: a **dedicated MSL pass chain** (e.g. `mslTranspiler` in `lib/Move/Transpiler.hs`), keeping the current one as the Move runtime chain. Candidates for reuse: `TypeWitness` (generics via witnesses), the address resolution of `PostProcessing`, `TraversalUtils`, the helpers in `Translations/Utils.hs`.
- Type inference (`inferExprType`) will need extending to the spec constructs.
- Planned chain after `annotateBindingsWithUUID` (step 6, user 2026-11-30): type witness → polymorphism → predicate grouping → post processing.

### Validator

- Unchanged: prelude, `Redeemer`, dispatch on the redeemer, signer extraction.
- In MSL mode each branch would evaluate something like `wf(S_i) ∧ wf(S_f) ∧ compiled spec ∧ frame(perm)` instead of running the function and calling `compare_tx_states` / `compare_assets`. Each `aborts_if e` contributes `¬e` (D7); how the clauses combine is still open in the PhD notes (see [Authority](#authority-the-phd-folder)).
- **State decoding (user, 2026-11-10):** the encoded states are what the current validator prelude already builds. `S_i` comes from the input UTxOs (`state_utils.get_tx_input_state(datum)`, plus the input assets via `coin_utils.add_assets_to_state`), and `S_f` from the output UTxOs (`state_utils.get_tx_output_state`). To check when implementing: today the output assets are compared separately (`compare_assets`) rather than merged into the output state, so `S_f` may need the same asset mirroring as `S_i`.
- **Coins (user, 2026-11-10):** contracts reach `aptos_framework::coin` only through the `CoinProxy` module from rosetta-redo, extended there so that it completely hides `CoinStore`. The compiler then **intercepts `CoinProxy`** (its functions and schemas) and applies its own rules. Coin balances stay in the library's existing mirror (the `__COIN__Coin<...>` keys of the state, from the real tx assets), hidden behind the `CoinProxy` translation. Fee handling follows the current prelude (`deduce_transaction_fees_from_assets`) unless decided otherwise. Since this shapes `enc`, check it against the PhD notes (e.g. the (Vis) side condition on projections) before implementing; the matching question there (`suggestions.md`, type-witness Q4) is still open (2026-11-30).
- **`aborts_if` and clause combination:** the reading of `aborts_if` is decided (D7: the validator checks `¬e` in the pre-state); the combination of the clauses is to be decided in the PhD folder, not here.
- New runtime helpers (e.g. the frame check over the key-value pairs of two states) go **into rosetta-redo first**, then `make sync-libs`; the vendored libraries are never edited here.

### Off-chain

In MSL mode a transaction builder still has to compute `S_f`. This is out of scope for now. The off-chain work ([offchain.md](offchain.md)) is **suspended**; the two tracks may proceed independently.

## Deviations (approved)

Deviations of this implementation from the PhD notes, each approved by the user.

| Date | Deviation | Reason |
|---|---|---|
| 2026-12-09 | Type parameters of specs are compiled to `Data`, with casts (`as_data` / `expect`) where generic and concrete types meet (MSL polymorphism pass, as in the Move runtime mode); the PhD notes' IR has `global⟨⟦τ⟧⟩` with closed types only and do not cover generics | The proof targets an intermediate representation close to, but not identical with, Aiken; Aiken cannot `expect` into a type parameter (approved by the user 2026-12-09; the PhD notes are not to be updated) |

## Progress

Each step is discussed with the user before coding. A major change caused by a problem the user had not anticipated (one not mentioned in the request, these notes or the PhD notes) is reported to the user and needs their explicit approval before it is made.

| Step | Description | State |
|---|---|---|
| 0 | Notes: this file, `CLAUDE.md` / `AGENTS.md` pointers, off-chain marked suspended | Done (2026-11-10) |
| 0.1 | Copy the spec-annotated Bet from rosetta-redo into `test/Bet/` (compiles and proves); temporary spec-less `test/BetNoSpec/` for the tests and the CLI (deleted in step 2) | Done (2026-11-12) |
| 1 | Agree the first MSL subset with the user, checked against the PhD notes | Partly done: the parsed subset is fixed (grammar comment in `lib/Move/AST.hs`, 2026-11-12); its semantics are still open in the PhD notes |
| 2 | Lexer / Token / Parser + AST for spec blocks, schemas, predicates and spec expressions (subset only); Move runtime mode ignores spec blocks; `TranspilerSpec` back on `test/Bet/`, delete `test/BetNoSpec/` | Done (2026-11-13): lexer, parser and AST, tested on the 7 rosetta scripts and `coin_proxy.move` (`LexerSpec`, `ParserSpec`, 2026-11-12); `stripSpecBlocksInRoot` drops specs and spec-only imports in the Move runtime mode (`SpecBlocksSpec`); `TranspilerSpec` on `test/Bet/`; `test/BetNoSpec/` deleted |
| 3 | CLI flag for the on-chain mode, dispatch in `src/Main.hs` / `lib/Move/Transpiler.hs` | Done (2026-11-16): `--onchain-mode msl\|move`, default `move` for now; `transpiler` renamed `moveTranspiler`; `mslTranspiler` stub that fails (tested in `TranspilerSpec`) |
| 4 | Design the MSL pipeline: AST and typing changes, reused passes, representation of `S_i` / `S_f` / `old` / ρ | Done (2026-11-26): the representation of `S_i` / `S_f` / `old` / ρ, the `let` rule, the target environment extension (type witnesses, signers), `publish` / `remove` as sugar and `include` expanded before compilation are decided in the PhD notes (summary in [Authority](#authority-the-phd-folder)); the passes to reuse and the extension of `inferExprType` to the spec constructs are decided when each pass is written |
| 5 | MSL passes (`mslTranspiler`) with tests | `traverseRootPostOrder` traverses spec blocks with a spec member mapper (2026-11-20; `TraversalUtilsSpec`). Each spec block has a fresh local scope, starting with the parameters of the target function for a function spec (from its `SpecBTFAnnotations`, error if missing; `result` ignored for now) and empty for a schema, then filled in order with spec variables (`TypeArrow` if they have type parameters) and spec lets (`inferExprType` of the mapped expression); `SpecBlock` / `SpecLet` / `SpecVariable` carry a UUID, assigned in order by `annotateBindingsWithUUID` (the spec block first, then its members, as for functions; `UtilsSpec`). Spec schemas are in the module scope and in the scope of the modules importing them (2026-11-23; `TraversalUtilsSpec`), typed `IntermediateTypeSpecSchema` with the identifiers of the schema's own type parameters and a copy of its `SpecVariable`s, annotated with the spec block's UUID (`resolveParametricType` / `isTypeParametric` reject that type on purpose). A spec schema with the same name as another top level of its root (struct, function, constant, schema) is an error ("spec schema name clash", user 2026-11-23). `mslTranspiler` runs `annotateSpecBlocks` (`lib/Move/TranslationsMSL/PreProcessingMSL.hs`, 2026-11-23; `PreProcessingMSLSpec`), which copies the type parameters and parameters of each function spec block's target function (same module or script, error if not found) into its `SpecBTFAnnotations`, before any traversal; then `stripMoveFunctions` (2026-11-23; `PreProcessingMSLSpec`), which removes every function of modules and scripts and the use members importing functions of the project's modules (user 2026-11-23: only user-defined functions; mixed uses keep their other members, a use left empty is removed, module imports and non-project imports such as `std::signer::{address_of}`, used by the Bet specs, are kept; since 2026-11-30 only while still referenced, see step 6); then `annotateBindingsWithUUID`, which gives the copied parameters fresh UUIDs (user 2026-11-23), then fails. Done (2026-11-26) |
| 5.1 | Spec schema inlining (`inlineSpecSchemas`, `lib/Move/TranslationsMSL/SpecInlining.hs`), design in [schema_inlining.md](schema_inlining.md) | Done (2026-11-26): each `include` of a function spec block is replaced by the schema's members (names qualified, schema lets renamed to fresh names, type parameters and variables substituted, premise of `p ==> S` copied into `ensures` / `aborts_if`, `modifies` unchanged); only `S{..}`, `S` and `p ==> s` are supported (`&&` and `if` fail with "not supported yet"); then the schemas and their imports are removed and the imports needed by the qualified names are added (`SpecInliningSpec`, Bet in it) |
| 6 | MSL transpilation passes after `annotateBindingsWithUUID`, in this order (user, 2026-11-30): **type witness** (as `translateTParamsInRoot`, extended to the spec blocks: a witness parameter per type parameter of a spec, witness arguments for the calls with type arguments, `tw_` prefix), **polymorphism**, **predicate grouping**, **post processing** | In progress. **Type witness done (2026-11-30):** `translateTParamsInSpecs` (`lib/Move/TranslationsMSL/TypeWitnessMSL.hs`, `TypeWitnessMSLSpec`), after `annotateBindingsWithUUID` and continuing its UUID counter. Each function spec block gets one `tw_<snake>` parameter (`IntermediateTypeWitnessType`, fresh UUID) per type parameter, appended to the parameters in its `SpecBTFAnnotations`; its type parameters are kept, renamed the same way, as is every occurrence inside the block; struct type parameters are renamed too. Every call with type arguments gets one witness argument per type argument, **appended last** (user 2026-11-30: `global<T>(a, tw)`, `exists<T>(a, tw)`, `publish<T>(a, v, tw)`, `remove<T>(a, tw)`, also inside `modifies`; the argument order of D10 is fixed at code generation); `old(e)` has no type arguments and gets none; struct literals are only renamed. Schemas are already inlined, so a schema block is an error (user 2026-11-30). The calls are resolved with the scope-based rewriting of `translateTParamsInRoot` (its helpers are now exported), through `traverseRootPostOrderMSL` (user 2026-11-30): the Move runtime library could not resolve the Bet specs (`global`, `publish`, `remove`, `old` in no scope; `aptos_framework::timestamp`, `coin::CoinStore`, `timestamp::spec_now_seconds` not stubbed), so `TraversalUtils.hs` has an MSL library, `mslStdLibScope` (the five built-ins with a trailing witness parameter; `inferExprType` gives `old(e)` the type of `e`) and `mslStdLibModules` (non-CPS stubs of `std::signer::address_of`, `aptos_framework::timestamp` and `aptos_framework::coin` with `Coin` and `CoinStore { coin }`; numbers `u64`, MSL's `num` not needed yet). `stripMoveFunctions` now also drops the imports of library modules that nothing references any more (user 2026-11-30: Bet's `use std::timestamp;`, used only by the Move code). Note: the pass forces the inferred type of every spec `let` in scope, so a `let` whose type `inferExprType` cannot infer makes it fail. **rewriteMSLBuiltinsAsIR done (2026-12-09):** `rewriteMSLBuiltinsAsIR` (`lib/Move/TranslationsMSL/MSLUtils.hs`, `MSLUtilsSpec`), right after the type witness pass and before polymorphism (user 2026-12-09: the built-ins become IR nodes before polymorphism). `[Root] -> [Root]` (no UUIDs). Inside the spec blocks, the calls of the built-ins, resolved through the scope by the UUID of their `mslStdLibScope` entry (`mslGlobalBuiltinUUID` … `mslOldBuiltinUUID` in `Utils.hs`, so a function with the same name is never captured), become the nodes `IntermediateMSLGlobal a T tw` (`global<T>(a, tw)`), `IntermediateExists a T tw` (`exists`, the node of the Move runtime mode) and `IntermediateMSLOld e τ` (`old(e)`, τ = `inferExprType e`; `old` loses its witness, user 2026-12-09). `publish<T>(a, v, tw)` is desugared into `old(!exists<T>(a, tw)) && global<T>(a, tw) == v` and `remove<T>(a, tw)` into `old(exists<T>(a, tw)) && !exists<T>(a, tw)` (user 2026-12-09; `a` and `tw` are duplicated). `modifies` conditions are rewritten too, for a uniform representation (the polymorphism pass is to add no cast there). `inferExprType` gives `IntermediateMSLGlobal` / `IntermediateMSLOld` their stored type. A malformed call, a schema block or an unannotated spec is an error. Note: τ inherits the field type resolution of `inferExprType` (see the known bug "Struct field types are resolved in the scope of the root reading the field": in Bet's `timeout_round`, `old(global<Bet::Bet<CoinType>>(..).value)` gets `Coin<tw_coin_type>`, a name the script does not import). **Next: polymorphism**, design agreed with the user (2026-12-09): `translatePolymorphismInSpecs :: [Root] -> [Root]` in `lib/Move/TranslationsMSL/PolymorphismMSL.hs`, after `rewriteMSLBuiltinsAsIR`, reusing `insertCasting`, `castExpr` and `rewriteTypeAsData` (to be exported by `Polymorphism.hs`). Phase 1 (casts, `traverseRootPostOrderMSL`): every `IntermediateMSLGlobal a T tw` becomes `as_data(node) as T`, **always**, even for a concrete `T`, since the stored value is `Data` (user 2026-12-09: the explicit cast goes in this pass, as for `IntermediateMoveFrom` in Move mode, not in the code generator); any other node falls through to `insertCasting`, so a generic library callee still gets its upcasts / downcasts (user 2026-12-09); `IntermediateExists` and `IntermediateMSLOld` get no cast, and `publish`'s `v` needs no upcast (it is compared with the typed `global`). A spec member mapper strips the outer cast from `modifies` conditions, which keep the shape `modifies IntermediateMSLGlobal(..)` for the frame check (user 2026-12-09). Phase 2: `transformBi (rewriteTypeAsData tParams)` over each function spec block, with the type parameters of its `SpecBTFAnnotations`, rewriting type arguments, cast targets, struct literals, the types stored in the IR nodes and the parameter types; the witness expressions are untouched, the type parameters are kept in the annotations (user 2026-12-09), struct declarations stay generic; a schema block or an unannotated spec is an error. The type parameter ↦ `Data` choice is the 2026-12-09 deviation (see [Deviations](#deviations-approved)) |
| 7 | Validator generation for MSL mode: new branch bodies, `wf` guard, `perm`-based frame check (helpers via rosetta-redo) | To do. Note: `stripMoveFunctions` removes the script entry functions, so the `Redeemer` must be built from each script's spec block (`SpecBTFAnnotations`) instead of `ScriptMainMetadata`. Still open in the PhD notes (2026-11-30, see [Authority](#authority-the-phd-folder)): the clause combination and the coins / `S_f` assets question |
| 8 | Bet end-to-end: golden `.ak` fixtures from `test/Bet/`, `aiken check` of `aiken_out/` | To do |
| 9 | Extend the subset gradually (more `include` forms such as `&&` and `if`, quantifiers, ...) | To do |
