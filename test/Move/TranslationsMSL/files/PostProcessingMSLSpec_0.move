module NamedAddr::Lib {
    struct S has key { v: u64 }
    struct W<phantom T> has key { s: S }
}
