use utils/common_utils.{Addr, ProgramState, TWitness}
use utils/global_storage_utils

/// A state of the IR specification language: the global storage only, without the local scopes of `CPS`
pub type State =
  ProgramState

/// Returns the resource stored under `state[addr][resource_type]`, as untyped `Data`
/// Fails if the address does not hold the resource
pub fn global_IR(addr: Addr, resource_type: TWitness, state: State) -> Data {
  global_storage_utils.internal_get_global_storage(addr, resource_type, state)
}

/// Returns True if the address holds the resource, meaning if `state[addr][resource_type]` exists
pub fn exists_IR(addr: Addr, resource_type: TWitness, state: State) -> Bool {
  global_storage_utils.exists(addr, resource_type, ([], state))
}
