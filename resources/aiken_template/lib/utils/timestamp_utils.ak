use aiken/collection/dict
use aiken/interval.{Finite}
use cardano/transaction.{Transaction}
use utils/common_utils.{Addr, CPS, ProgramState, TWitness, TypeWithnessC}
use utils/global_storage_utils
use utils/ir_utils.{State}

/// Defined internally in Move, the resource holding the current time
pub type CurrentTimeMicroseconds {
  microseconds: Int,
}

/// Address holding `CurrentTimeMicroseconds`, as the compiler prints `@aptos_framework`
const aptos_framework_address: Addr = "aptos_framework"

const current_time_resource_type: TWitness =
  TypeWithnessC("CurrentTimeMicroseconds", [])

/// Largest Tx validity range in milliseconds that is accepted for calculating the timestamp
const timestamp_range_threshold: Int = 120000

/// Returns the current time of the given state, in seconds (rounded down)
/// Fails if the state does not hold `CurrentTimeMicroseconds`
pub fn spec_now_seconds(state: State) -> Int {
  expect CurrentTimeMicroseconds { microseconds }: CurrentTimeMicroseconds =
    ir_utils.global_IR(
      aptos_framework_address,
      current_time_resource_type,
      state,
    )
  microseconds / 1000000
}

/// Defined in the Move framework, returns the current time in seconds (rounded down)
/// Fails if the timestamp was not added to the state
pub fn now_seconds(cps: CPS) -> (Int, CPS) {
  (spec_now_seconds(cps.2nd), cps)
}

/// Publishes the current time in the state, when the transaction has a finite
/// validity range whose duration is below 120 seconds. The time is the midpoint
/// of the lower and upper bounds (milliseconds), stored in microseconds.
/// If either bound is missing, the returned state holds no time.
/// A validity range at or above the threshold aborts.
/// A time already in the state (e.g. coming from the datum) is never kept.
pub fn add_timestamp_to_state(transaction: Transaction, state: State) -> State {
  let state = remove_timestamp_from_state(state)
  let validity_range = transaction.validity_range

  when
    (
      validity_range.lower_bound.bound_type,
      validity_range.upper_bound.bound_type,
    )
  is {
    (Finite(lower_bound), Finite(upper_bound)) -> {
      let duration = upper_bound - lower_bound
      if duration >= timestamp_range_threshold {
        fail @"Transaction validity range exceeds timestamp threshold"
      } else {
        let time =
          CurrentTimeMicroseconds {
            microseconds: ( lower_bound + upper_bound ) / 2 * 1000,
          }
        global_storage_utils.internal_move_to(
          aptos_framework_address,
          current_time_resource_type,
          time,
          ([], state),
        ).2nd
      }
    }
    _ -> state
  }
}

/// Same as `add_timestamp_to_state`, on the global storage of the CPS
pub fn add_timestamp_to_cps(transaction: Transaction, cps: CPS) -> CPS {
  let (scopes, state) = cps
  (scopes, add_timestamp_to_state(transaction, state))
}

/// Removes the current time, and its address if it holds nothing else
/// To be called before comparing the state with the output datum
pub fn remove_timestamp_from_state(state: State) -> State {
  let ProgramState(state_dict) = state

  when dict.get(state_dict, aptos_framework_address) is {
    None -> state
    Some(sub_state) -> {
      let sub_state =
        dict.delete(
          sub_state,
          common_utils.internal_map_type_to_str(current_time_resource_type),
        )
      if dict.is_empty(sub_state) {
        ProgramState(dict.delete(state_dict, aptos_framework_address))
      } else {
        ProgramState(
          dict.insert(state_dict, aptos_framework_address, sub_state),
        )
      }
    }
  }
}
