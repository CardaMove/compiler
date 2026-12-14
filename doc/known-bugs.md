# Known bugs

Confirmed bugs not fixed yet. Remove an entry in the same change that fixes it.

## `include S<T>;` without braces does not parse

- **Where:** `lib/Move/Parser.y`, rule `Term`: the variable alternative `NameAccessChain %prec LOWER` (producing `NameAccessChainExpr`) takes no type arguments, so a bare generic schema name is read as `S < T >` and fails on what follows.
- **Reproduce:** parse `module A::M { spec schema S<T> {} spec f { include S<u64>; } }` → `Parse error on tokens: [TokenSeparatorSemiColon, …]`. Same for `include S<u64> && …`.
- **Impact:** valid MSL; the brace form `include S<u64> {};` works, and Bet always uses it. A non-generic `include S;` parses.
- **Suggested fix:** accept `NameAccessChain TypeArgs` as a term in spec contexts (e.g. parse it as a `NamedStructExpr` with no fields, which `inlineSpecSchemas` already handles), taking care of the `<` / `>` ambiguity with comparisons that `TokenOperatorWhiteLt` resolves today.

## Struct field types are resolved in the scope of the root reading the field

- **Where:** `lib/Move/Translations/Utils.hs`, `inferExprType` on a `DotAccess` (and `resolveParametricType`): the declared type of a field, written with the names visible in the struct's own module (e.g. `value: Coin<CoinType>` in `BetAddr::Bet`), is looked up with `getNacFromScopes` in the scopes of the root that reads the field.
- **Reproduce:** in a script that imports `BetAddr::Bet` and `aptos_framework::coin::{CoinStore}` but not `Coin` (as `test/Bet/scripts/timeout_round.move`), infer the type of `global<Bet::Bet<CoinType>>(a).value.value` (e.g. as a spec `let` in MSL mode, whose type `translateTParamsInSpecs` forces): `Name access chain not found on the scope: LocalNameAccessChain (Identifier "Coin")`. Found on 2026-11-30 with the `CoinStore { coin: Coin<CoinType> }` stub of `mslStdLibModules`, worked around there by writing the field type fully qualified (`aptos_framework::coin::Coin`).
- **Impact:** works only when the reading root happens to import the same names; Bet passes today. Since 2026-12-09 `rewriteMSLBuiltinsAsIR` stores the inferred type of the argument of `old` in `IntermediateMSLOld`: in Bet's `timeout_round` the type of `old(global<Bet::Bet<CoinType>>(round.player1).value)` is `Coin<tw_coin_type>`, which the script cannot resolve (harmless until a later pass looks it up), and `old(global<A::S>(a).v.w)` in a module importing only `A`, with `S { v: C }` and `C` imported by `A` from another module, fails in `rewriteMSLBuiltinsAsIR` with `Name access chain not found on the scope: LocalNameAccessChain (Identifier "C")`.
- **Suggested fix:** qualify the field types with the declaring module when building the scope entry of a struct (`getRootIdentifiers` / `buildImportedScope`), so that they resolve in any root importing that module.

## Fully qualified library calls in specs are not resolved by the MSL scope

- **Where:** `lib/Move/Translations/TraversalUtils.hs` (`traverseRootPostOrderMSL` with `mslStdLibModules`), surfacing in `translateTParamsInSpecs` (`lib/Move/TranslationsMSL/TypeWitnessMSL.hs`): an `UnaliasedNameAccessChain` to a library module (e.g. `std::signer::address_of`) is not found in the MSL scope.
- **Reproduce:** in a spec, write `std::signer::address_of(s)` without any `use std::signer`, then run `mslTranspiler`: it fails in `translateTParamsInSpecs`. With `use std::signer;` and `signer::address_of(s)` it works (found on 2026-12-14 while writing `PostProcessingMSLSpec`).
- **Impact:** valid MSL is rejected; Bet always imports the library modules, so it is not affected.
- **Suggested fix:** resolve unaliased chains whose address and module match one of `mslStdLibModules` in the scope lookup, as is done for imported ones.
