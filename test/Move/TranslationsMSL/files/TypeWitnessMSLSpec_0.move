module NamedAddr::TypeWitnessMSL {
    use std::signer::{address_of};

    struct Box<T> has key, store {
        value: T
    }

    struct Pair<phantom CoinType, phantom OtherType> has key {
        amount: u64
    }

    fun deposit<CoinType, OtherType>(s: &signer, amount: u64) {
        abort 0
    }

    spec deposit {
        let addr = address_of(s);
        let pre = old(global<Pair<CoinType, OtherType>>(addr).amount);
        aborts_if !exists<Pair<CoinType, OtherType>>(addr);
        ensures global<Pair<CoinType, OtherType>>(addr).amount == pre + amount;
        ensures publish<Box<u64>>(addr, Box<u64> { value: amount });
        ensures remove<Box<Box<OtherType>>>(addr);
        modifies global<Pair<CoinType, OtherType>>(addr);
    }

    fun plain(x: u64) {
        abort 0
    }

    spec plain {
        ensures x == x;
    }
}
