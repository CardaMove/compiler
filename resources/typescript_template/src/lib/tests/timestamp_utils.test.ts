import { describe, expect, test } from "vitest";
import { Data, int, str, toBigInt } from "../stdlib/data";
import * as dict from "../stdlib/dict";
import * as interval from "../stdlib/interval";
import * as transaction from "../stdlib/transaction";
import { CPS, ProgramState } from "../utils/common_utils";
import { State } from "../utils/ir_utils";
import {
  CurrentTimeMicroseconds,
  add_timestamp_to_cps,
  add_timestamp_to_state,
  now_seconds,
  remove_timestamp_from_state,
  spec_now_seconds,
} from "../utils/timestamp_utils";
import { expectDataEqual, insert_all } from "./helpers";

function transaction_with_range(range: interval.Interval): transaction.TxView {
  return { ...transaction.placeholder(), validity_range: range };
}

function expectCpsEqual([scopes_a, state_a]: CPS, [scopes_b, state_b]: CPS): void {
  expect(scopes_a.length).toBe(scopes_b.length);
  scopes_a.forEach((scope, i) => expectDataEqual(scope, scopes_b[i]));
  expectDataEqual(state_a, state_b);
}

/** A state holding only the current time */
function clock_state(microseconds: number): State {
  const sub_state = dict.insert<Data>(
    dict.empty(),
    str("CurrentTimeMicroseconds"),
    CurrentTimeMicroseconds(int(microseconds)),
  );
  return ProgramState(dict.insert(dict.empty(), str("aptos_framework"), sub_state));
}

const missing_clock = "internal_get_global_storage: Missing resource addr";

describe("lib/tests/timestamp_utils_tests.ak", () => {
  test("timestamp_utils_test", () => {
    const cps: CPS = [[], clock_state(42000000)];

    const [timestamp, returned_cps] = now_seconds(cps);

    expect(toBigInt(timestamp)).toBe(42n);
    expectCpsEqual(returned_cps, cps);
  });

  test("now_seconds_reads_updated_timestamp", () => {
    const cps: CPS = [[dict.empty()], clock_state(1000000000)];

    const [timestamp, returned_cps] = now_seconds(cps);
    const [same_timestamp] = now_seconds(returned_cps);

    expect(toBigInt(timestamp)).toBe(1000n);
    expect(toBigInt(same_timestamp)).toBe(1000n);
  });

  test("now_seconds_is_in_seconds", () => {
    const tx = transaction_with_range(interval.between(1700000000000, 1700000060000));
    // No scope is needed: the time is in the global storage
    const cps = add_timestamp_to_cps(tx, [[], ProgramState(dict.empty())]);

    expect(toBigInt(now_seconds(cps)[0])).toBe(1700000030n);
  });

  test("now_seconds_missing_clock_fail", () => {
    expect(() => now_seconds([[dict.empty()], ProgramState(dict.empty())])).toThrow(missing_clock);
  });

  test("spec_now_seconds_rounds_down", () => {
    expect(toBigInt(spec_now_seconds(clock_state(5999999)))).toBe(5n);
  });

  test("spec_now_seconds_missing_clock_fail", () => {
    expect(() => spec_now_seconds(ProgramState(dict.empty()))).toThrow(missing_clock);
  });

  test("add_timestamp_replaces_existing_time", () => {
    const tx = transaction_with_range(interval.between(1000, 1100));

    expectDataEqual(add_timestamp_to_state(tx, clock_state(99)), clock_state(1050000));
  });

  test("add_timestamp_unbounded_drops_existing_time", () => {
    expectDataEqual(add_timestamp_to_state(transaction.placeholder(), clock_state(99)), ProgramState(dict.empty()));
  });

  test("remove_timestamp_from_state_keeps_the_rest", () => {
    const rest = dict.insert<Data>(dict.empty(), str("other"), int(1));
    const time = CurrentTimeMicroseconds(int(5));
    const state = ProgramState(
      insert_all(dict.empty(), [
        [str("aptos_framework"), dict.insert<Data>(rest, str("CurrentTimeMicroseconds"), time)],
        [str("addr1"), rest],
      ]),
    );

    expectDataEqual(
      remove_timestamp_from_state(state),
      ProgramState(
        insert_all(dict.empty(), [
          [str("aptos_framework"), rest],
          [str("addr1"), rest],
        ]),
      ),
    );
  });

  test("remove_timestamp_undoes_add", () => {
    const tx = transaction_with_range(interval.between(1000, 1100));
    const state = ProgramState(
      dict.insert(dict.empty(), str("addr1"), dict.insert<Data>(dict.empty(), str("key1"), int(1))),
    );

    expectDataEqual(remove_timestamp_from_state(add_timestamp_to_state(tx, state)), state);
  });

  test("add_timestamp_to_cps_ignores_unbounded_range", () => {
    const cps: CPS = [[dict.empty()], ProgramState(dict.empty())];
    const updated_cps = add_timestamp_to_cps(transaction.placeholder(), cps);

    expectCpsEqual(updated_cps, cps);
  });

  test("add_timestamp_to_cps_sets_midpoint_for_small_range", () => {
    const tx = transaction_with_range(interval.between(1000, 1100));
    const cps: CPS = [[dict.empty()], ProgramState(dict.empty())];

    const updated_cps = add_timestamp_to_cps(tx, cps);

    expectCpsEqual(updated_cps, [[dict.empty()], clock_state(1050000)]);
  });

  test("add_timestamp_to_cps_fails_for_large_range", () => {
    const tx = transaction_with_range(interval.between(1000, 1000000));
    const cps: CPS = [[dict.empty()], ProgramState(dict.empty())];

    expect(() => add_timestamp_to_cps(tx, cps)).toThrow("Transaction validity range exceeds timestamp threshold");
  });
});
