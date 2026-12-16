/** Port of `lib/utils/ir_utils.ak` */
import { Data } from "../stdlib/data";
import { Addr, ProgramState, TWitness } from "./common_utils";
import { exists, internal_get_global_storage } from "./global_storage_utils";

/** A state of the IR specification language: the global storage only, without the local scopes of `CPS` */
export type State = ProgramState;

/**
 * Returns the resource stored under `state[addr][resource_type]`, as untyped `Data`
 * Fails if the address does not hold the resource
 */
export function global_IR(addr: Addr, resource_type: TWitness, state: State): Data {
  return internal_get_global_storage(addr, resource_type, state);
}

/** Returns True if the address holds the resource, meaning if `state[addr][resource_type]` exists */
export function exists_IR(addr: Addr, resource_type: TWitness, state: State): boolean {
  return exists(addr, resource_type, [[], state]);
}
