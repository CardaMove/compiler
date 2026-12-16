/** Port of `lib/utils/timestamp_utils.ak` */
import { ConStr0, Integer } from "@meshsdk/core";
import { Data, expect_fail, fail, int, isConstr, isInt, str, toBigInt } from "../stdlib/data";
import * as dict from "../stdlib/dict";
import { TxView } from "../stdlib/transaction";
import { Addr, CPS, ProgramState, TWitness, TypeWithnessC, internal_map_type_to_str } from "./common_utils";
import { internal_move_to } from "./global_storage_utils";
import { State, global_IR } from "./ir_utils";

/** Defined internally in Move, the resource holding the current time: `CurrentTimeMicroseconds { microseconds }` */
export type CurrentTimeMicroseconds = ConStr0<[Integer]>;

export function CurrentTimeMicroseconds(microseconds: Integer): CurrentTimeMicroseconds {
  return { constructor: 0, fields: [microseconds] };
}

/** `if data is CurrentTimeMicroseconds`: constructor 0 with exactly one `Int` field */
export function is_current_time_microseconds(data: Data): data is CurrentTimeMicroseconds {
  return isConstr(data) && Number(data.constructor) === 0 && data.fields.length === 1 && isInt(data.fields[0]);
}

/** Address holding `CurrentTimeMicroseconds`, as the compiler prints `@aptos_framework` */
const aptos_framework_address: Addr = str("aptos_framework");

const current_time_resource_type: TWitness = TypeWithnessC(str("CurrentTimeMicroseconds"), []);

/** Largest Tx validity range in milliseconds that is accepted for calculating the timestamp */
const timestamp_range_threshold = 120000n;

/** Aiken's `/` rounds towards negative infinity, while `bigint` division truncates towards zero */
function floor_div(a: bigint, b: bigint): bigint {
  const q = a / b;
  return a % b !== 0n && a < 0n !== b < 0n ? q - 1n : q;
}

/**
 * Returns the current time of the given state, in seconds (rounded down)
 * Fails if the state does not hold `CurrentTimeMicroseconds`
 */
export function spec_now_seconds(state: State): Integer {
  const time = global_IR(aptos_framework_address, current_time_resource_type, state);
  if (!is_current_time_microseconds(time)) {
    return expect_fail("CurrentTimeMicroseconds { microseconds }: CurrentTimeMicroseconds = ir_utils.global_IR(...)");
  }
  return int(floor_div(toBigInt(time.fields[0]), 1000000n));
}

/**
 * Defined in the Move framework, returns the current time in seconds (rounded down)
 * Fails if the timestamp was not added to the state
 */
export function now_seconds(cps: CPS): [Integer, CPS] {
  return [spec_now_seconds(cps[1]), cps];
}

/**
 * Publishes the current time in the state, when the transaction has a finite
 * validity range whose duration is below 120 seconds. The time is the midpoint
 * of the lower and upper bounds (milliseconds), stored in microseconds.
 * If either bound is missing, the returned state holds no time.
 * A validity range at or above the threshold aborts.
 * A time already in the state (e.g. coming from the datum) is never kept.
 */
export function add_timestamp_to_state(transaction: TxView, state: State): State {
  const without_time = remove_timestamp_from_state(state);
  const [lower_bound, upper_bound] = transaction.validity_range.fields;
  const [lower_type] = lower_bound.fields;
  const [upper_type] = upper_bound.fields;

  // Finite(bound) is constructor 1
  if (Number(lower_type.constructor) !== 1 || Number(upper_type.constructor) !== 1) {
    return without_time;
  }
  const lower = toBigInt(lower_type.fields[0] as Integer);
  const upper = toBigInt(upper_type.fields[0] as Integer);

  const duration = upper - lower;
  if (duration >= timestamp_range_threshold) {
    return fail("Transaction validity range exceeds timestamp threshold");
  }
  const time = CurrentTimeMicroseconds(int(floor_div(lower + upper, 2n) * 1000n));

  return internal_move_to(aptos_framework_address, current_time_resource_type, time, [[], without_time])[1];
}

/** Same as `add_timestamp_to_state`, on the global storage of the CPS */
export function add_timestamp_to_cps(transaction: TxView, [scopes, state]: CPS): CPS {
  return [scopes, add_timestamp_to_state(transaction, state)];
}

/**
 * Removes the current time, and its address if it holds nothing else
 * To be called before comparing the state with the output datum
 */
export function remove_timestamp_from_state(state: State): State {
  const [state_dict] = state.fields;

  const framework_state = dict.get(state_dict, aptos_framework_address);
  if (framework_state === undefined) {
    return state;
  }
  const sub_state = dict.delete(framework_state, internal_map_type_to_str(current_time_resource_type));

  return dict.is_empty(sub_state)
    ? ProgramState(dict.delete(state_dict, aptos_framework_address))
    : ProgramState(dict.insert(state_dict, aptos_framework_address, sub_state));
}
