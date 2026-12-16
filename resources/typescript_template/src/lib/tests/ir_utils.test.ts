import { describe, expect, test } from "vitest";
import { Data, int, str } from "../stdlib/data";
import * as dict from "../stdlib/dict";
import { ProgramState, TypeWithnessC } from "../utils/common_utils";
import { State, exists_IR, global_IR } from "../utils/ir_utils";
import { expectDataEqual, insert_all } from "./helpers";

const round_lovelace = TypeWithnessC(str("Round"), [TypeWithnessC(str("lovelace"), [])]);

function sample_state(): State {
  return ProgramState(
    insert_all(dict.empty(), [
      [
        str("addr1"),
        insert_all<Data>(dict.empty(), [
          [str("Round<lovelace>"), int(42)],
          [str("Config"), str("cfg")],
        ]),
      ],
      [str("addr2"), dict.empty<Data>()],
    ]),
  );
}

describe("lib/tests/ir_utils_tests.ak", () => {
  test("global_ir_returns_resource", () => {
    expectDataEqual(global_IR(str("addr1"), round_lovelace, sample_state()), int(42));
  });

  test("global_ir_missing_resource_fail", () => {
    expect(() => global_IR(str("addr2"), round_lovelace, sample_state())).toThrow(
      /^internal_get_global_storage: Missing resource$/,
    );
  });

  test("global_ir_missing_address_fail", () => {
    expect(() => global_IR(str("addr3"), round_lovelace, sample_state())).toThrow(
      /^internal_get_global_storage: Missing resource addr$/,
    );
  });

  test("exists_ir_finds_resource", () => {
    expect(exists_IR(str("addr1"), round_lovelace, sample_state())).toBe(true);
    expect(exists_IR(str("addr1"), TypeWithnessC(str("Config"), []), sample_state())).toBe(true);
  });

  test("exists_ir_missing_resource", () => {
    expect(exists_IR(str("addr2"), round_lovelace, sample_state())).toBe(false);
  });

  test("exists_ir_missing_address", () => {
    expect(exists_IR(str("addr3"), round_lovelace, sample_state())).toBe(false);
  });

  test("exists_ir_distinguishes_type_arguments", () => {
    const round_other = TypeWithnessC(str("Round"), [TypeWithnessC(str("other"), [])]);

    expect(exists_IR(str("addr1"), round_other, sample_state())).toBe(false);
  });
});
