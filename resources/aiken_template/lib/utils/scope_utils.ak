use aiken/collection/dict.{Dict}
use aiken/collection/list
use aiken/collection/pairs
use aiken/primitive/bytearray
use aiken/primitive/string
use utils/common_utils.{CPS, Ident, Scope, ScopePtr}

/// GET an identifier from the scopes.
/// Throws an error if the identifier is not found
/// Used for translating `IntermediateGetLocalState`
/// A manual casting must be performed after this call
pub fn get_scope(ident: Ident, (scopes, gs): CPS) -> Data {
  when scopes is {
    [] -> fail common_utils.fail_msg("Identifier not in scope: ", ident)
    [scope, ..scopes] ->
      when dict.get(scope, ident) is {
        Some([]) ->
          fail common_utils.fail_msg(
            "Accessing uninitialized variable: ",
            ident,
          )
        Some([x, ..]) -> x
        None -> get_scope(ident, (scopes, gs))
      }
  }
}

/// POST of a new identifier on the scope.
/// Translation for `IntermediatePostLocalState`
/// If the same identifier already exists in an outer scope, it shadows it
/// If the identifier already exists in the same scope, it is rebinded
///
/// Note how the expression can not be Nothing. In the case of a binding without expression, pass Void.
/// The compiler has already ensured that no access to uninitialized variable is performed
pub fn post_scope(ident: Ident, expr: Data, (scopes, gs): CPS) -> CPS {
  (
    when scopes is {
      [] -> fail @"Empty scopes"
      [scope, ..scopes] ->
        [
          dict.insert_with(
            scope,
            ident,
            [expr],
            with: fn(_, existing, _) { Some([expr, ..existing]) },
          ),
          ..scopes
        ]
    },
    gs,
  )
}

/// PUT of an existing identifier on the scope
/// Translation for `IntermediatePutLocalState`
/// Updates the binding that `get_scope` reads: the latest one, in the innermost scope holding the identifier.
/// So a nested block can assign to a variable declared outside of it
/// Throws an error if the identifier is not found
pub fn put_scope(
  ident: Ident,
  additional_fields: List<Int>,
  expr: Data,
  (scopes, gs): CPS,
) -> CPS {
  (internal_put_scopes(ident, additional_fields, expr, scopes), gs)
}

fn internal_put_scopes(
  ident: Ident,
  additional_fields: List<Int>,
  expr: Data,
  scopes: List<Scope>,
) -> List<Scope> {
  when scopes is {
    [] ->
      fail common_utils.fail_msg(
        "Identifier not in scope when PUT-ting: ",
        ident,
      )
    [scope, ..outer_scopes] ->
      when dict.get(scope, ident) is {
        Some([]) ->
          fail common_utils.fail_msg("PUT-ting uninitialized variable: ", ident)
        Some([bind, ..binds]) ->
          [
            dict.insert(
              scope,
              ident,
              [
                common_utils.internal_put_data(bind, additional_fields, expr),
                ..binds
              ],
            ),
            ..outer_scopes
          ]
        None ->
          [
            scope,
            ..internal_put_scopes(ident, additional_fields, expr, outer_scopes)
          ]
      }
  }
}

/// PUSH-es a new local scope on top of the existing
pub fn push_scope((scopes, gs): CPS) -> CPS {
  ([dict.empty, ..scopes], gs)
}

///POP-s the topmost scope
pub fn pop_scope((scopes, gs): CPS) -> CPS {
  (
    when scopes is {
      [] -> fail @"Cannot POP empty scopes"
      [_, ..scopes] -> scopes
    },
    gs,
  )
}
