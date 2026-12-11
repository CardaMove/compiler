module NamedAddr::IRConversion {
    struct Counter<phantom CoinType> has key {
        amount: u64
    }

    struct Box<T> has key, store {
        value: T
    }

    fun touch(a: address) {
        abort 0
    }

    // A spec block of a module: not converted
    spec touch {
        ensures exists<Box<u64>>(a);
    }
}
