import { describe, expect, test } from "vitest";
import { int, str } from "../stdlib/data";
import * as dict from "../stdlib/dict";
import { CPS, ProgramState, ScopePtr } from "../utils/common_utils";
import { get_scope, pop_scope, post_scope, push_scope, put_scope } from "../utils/scope_utils";
import { expectDataEqual } from "./helpers";

const empty_cps: CPS = [[dict.empty()], ProgramState(dict.empty())];

function expectCpsEqual([scopes_a, state_a]: CPS, [scopes_b, state_b]: CPS): void {
  expectDataEqual({ list: scopes_a }, { list: scopes_b });
  expectDataEqual(state_a, state_b);
}

describe("lib/tests/scope_utils_tests.ak", () => {
  test("put_scope_outer_variable_test", () => {
    let cps = post_scope(str("x"), int(1), empty_cps);
    // Two nested blocks, the inner one assigning to a variable declared outside of both
    cps = put_scope(str("x"), [], int(7), push_scope(push_scope(cps)));

    expectDataEqual(get_scope(str("x"), cps), int(7));
    expectCpsEqual(pop_scope(pop_scope(cps)), post_scope(str("x"), int(7), empty_cps));
  });

  test("put_scope_shadowed_variable_test", () => {
    let cps = post_scope(str("x"), int(1), empty_cps);
    cps = post_scope(str("x"), int(2), push_scope(cps));
    cps = put_scope(str("x"), [], int(7), cps);

    // Only the variable of the innermost block is updated
    expectDataEqual(get_scope(str("x"), cps), int(7));
    expectDataEqual(get_scope(str("x"), pop_scope(cps)), int(1));
  });

  test("put_scope_latest_binding_test", () => {
    const cps = post_scope(str("x"), int(2), post_scope(str("x"), int(1), empty_cps));

    expectCpsEqual(put_scope(str("x"), [], int(7), cps), [
      [dict.insert(dict.empty(), str("x"), { list: [int(7), int(1)] })],
      ProgramState(dict.empty()),
    ]);
  });

  test("put_scope_outer_variable_fields_test", () => {
    let cps = post_scope(str("p"), ScopePtr(int(1), str("a"), int(2)), empty_cps);
    cps = put_scope(str("p"), [int(2)], int(7), push_scope(cps));

    // The other fields are kept
    expectDataEqual(get_scope(str("p"), pop_scope(cps)), ScopePtr(int(1), str("a"), int(7)));
  });

  test("put_scope_missing_variable_fail", () => {
    expect(() => put_scope(str("y"), [], int(7), post_scope(str("x"), int(1), empty_cps))).toThrow(
      "Identifier not in scope when PUT-ting: y",
    );
  });
});
