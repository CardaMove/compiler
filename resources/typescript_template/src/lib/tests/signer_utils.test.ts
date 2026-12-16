import { describe, expect, test } from "vitest";
import { str } from "../stdlib/data";
import * as dict from "../stdlib/dict";
import { CPS, ProgramState, Reference } from "../utils/common_utils";
import { make_ref } from "../utils/reference_utils";
import { post_scope, push_scope } from "../utils/scope_utils";
import { Signer, address_of, address_of_IR } from "../utils/signer_utils";
import { expectDataEqual } from "./helpers";

describe("lib/tests/signer_utils_tests.ak", () => {
  test("address_of_ir_test", () => {
    expectDataEqual(address_of_IR(Signer(str("addr1"))), str("addr1"));
  });

  test("address_of_reads_signer_reference_test", () => {
    // As in a generated validator: the signer is stored in the initial scope,
    // and the entry function pushes its own scope
    let cps: CPS = [[dict.empty()], ProgramState(dict.empty())];
    cps = post_scope(str("arg0"), Signer(str("addr1")), cps);
    const signer: Reference<Signer> = make_ref<Signer>(str("arg0"), [], cps);
    cps = push_scope(cps);

    const [addr, returned_cps] = address_of(signer, cps);

    expectDataEqual(addr, str("addr1"));
    expect(returned_cps).toEqual(cps);
  });
});
