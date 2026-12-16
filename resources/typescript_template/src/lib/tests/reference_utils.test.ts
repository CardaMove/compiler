import { describe, expect, test } from "vitest";
import { as_data } from "../utils/common_utils";
import { int, isInt, str, toBigInt } from "../stdlib/data";
import * as dict from "../stdlib/dict";
import {
  CPS,
  GlobalStorageRef,
  ProgramState,
  Reference,
  ScopePtr,
  ScopeRef,
  TypeWithnessC,
  reference,
} from "../utils/common_utils";
import { deref, extend_ref, make_ref, put_deref } from "../utils/reference_utils";
import { get_scope, pop_scope, post_scope, push_scope } from "../utils/scope_utils";
import { expectDataEqual, insert_all } from "./helpers";

/** "x" is bound twice in the bottom scope (1, then 2), and "y" once in the scope above */
function two_scopes(): CPS {
  let cps: CPS = [[dict.empty()], ProgramState(dict.empty())];
  cps = post_scope(str("x"), int(1), cps);
  cps = post_scope(str("x"), int(2), cps);
  cps = push_scope(cps);
  return post_scope(str("y"), int(3), cps);
}

describe("lib/tests/reference_utils_tests.ak", () => {
  test("extend_ref_appends_fields_test", () => {
    const ptr = ScopePtr(int(0), str("x"), int(0));
    const [, fields] = extend_ref(reference(ScopeRef(ptr), [int(1), int(2)]), [int(3), int(4)]).list;
    expectDataEqual(fields, { list: [int(1), int(2), int(3), int(4)] });
  });

  test("extend_ref_preserves_variant_test", () => {
    const tw = TypeWithnessC(str("Coin"), []);
    const ref: Reference = reference(GlobalStorageRef(str("addr1"), tw), [int(0)]);
    const [variant] = extend_ref(ref, [int(1)]).list;
    expectDataEqual(variant, GlobalStorageRef(str("addr1"), tw));
  });

  test("extend_ref_empty_extra_fields_test", () => {
    const ptr = ScopePtr(int(0), str("x"), int(0));
    const [, fields] = extend_ref(reference(ScopeRef(ptr), [int(1), int(2)]), []).list;
    expectDataEqual(fields, { list: [int(1), int(2)] });
  });

  test("deref_global_storage_ref_with_fields_test", () => {
    // Store ScopePtr(99, "k", 3) at state["addr1"]["Resource"]
    // A Reference with fields [2] should read binding_idx = 3
    const stored = as_data(ScopePtr(int(99), str("k"), int(3)));
    const tw = TypeWithnessC(str("Resource"), []);
    const addr = str("addr1");
    const state = ProgramState(insert_all(dict.empty(), [[addr, insert_all(dict.empty(), [[str("Resource"), stored]])]]));
    const ref: Reference = reference(GlobalStorageRef(addr, tw), [int(2)]);
    const val = deref(ref, [[], state]);
    expect(isInt(val) && toBigInt(val)).toBe(3n);
  });

  test("put_deref_global_storage_ref_with_fields_test", () => {
    // Same setup: overwrite binding_idx (field [2]) from 3 to 99
    const stored = as_data(ScopePtr(int(99), str("k"), int(3)));
    const tw = TypeWithnessC(str("Resource"), []);
    const addr = str("addr1");
    const state = ProgramState(insert_all(dict.empty(), [[addr, insert_all(dict.empty(), [[str("Resource"), stored]])]]));
    const ref: Reference = reference(GlobalStorageRef(addr, tw), []);
    const new_cps = put_deref(ref, [int(2)], as_data(int(99)), [[], state]);
    const check_ref: Reference = reference(GlobalStorageRef(addr, tw), [int(2)]);
    const new_val = deref(check_ref, new_cps);
    expect(isInt(new_val) && toBigInt(new_val)).toBe(99n);
  });

  test("make_ref_counts_from_the_bottom_test", () => {
    expectDataEqual(
      make_ref(str("x"), [], two_scopes()),
      reference(ScopeRef(ScopePtr(int(0), str("x"), int(1))), []),
    );
    expectDataEqual(
      make_ref(str("y"), [int(4)], two_scopes()),
      reference(ScopeRef(ScopePtr(int(1), str("y"), int(0))), [int(4)]),
    );
  });

  test("make_ref_then_deref_test", () => {
    const cps = two_scopes();

    expectDataEqual(deref(make_ref(str("x"), [], cps), cps), int(2));
    expectDataEqual(deref(make_ref(str("y"), [], cps), cps), int(3));
  });

  test("make_ref_then_put_deref_test", () => {
    const ref_x = make_ref(str("x"), [], two_scopes());
    const cps = put_deref(ref_x, [], int(7), two_scopes());

    expectDataEqual(deref(ref_x, cps), int(7));
    // The variable in the outer scope is updated, and the other one is not
    expectDataEqual(get_scope(str("y"), cps), int(3));
    expectDataEqual(get_scope(str("x"), pop_scope(cps)), int(7));
  });

  test("ref_survives_new_scopes_and_bindings_test", () => {
    let cps: CPS = [[dict.empty()], ProgramState(dict.empty())];
    cps = post_scope(str("x"), int(1), cps);
    const ref = make_ref(str("x"), [], cps);
    // Shadows "x" in the same scope, then in a new one
    cps = post_scope(str("x"), int(2), cps);
    cps = post_scope(str("x"), int(3), push_scope(cps));
    cps = put_deref(ref, [], int(7), cps);

    expectDataEqual(deref(ref, cps), int(7));
    expectDataEqual(get_scope(str("x"), cps), int(3));
    expectDataEqual(get_scope(str("x"), pop_scope(cps)), int(2));
  });

  test("scope_ref_with_fields_test", () => {
    let cps: CPS = [[dict.empty()], ProgramState(dict.empty())];
    cps = post_scope(str("p"), ScopePtr(int(99), str("k"), int(3)), cps);
    const ref = make_ref(str("p"), [int(2)], cps);
    const cps_after = put_deref(ref, [], int(5), cps);

    expectDataEqual(deref(ref, cps), int(3));
    expectDataEqual(get_scope(str("p"), cps_after), ScopePtr(int(99), str("k"), int(5)));
  });
});
