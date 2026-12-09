module NamedAddr::MSLUtils {
    use std::signer::{address_of};

    struct Box<T> has key, store {
        value: T
    }

    struct Counter<phantom CoinType> has key {
        amount: u64
    }

    fun deposit<CoinType>(s: &signer, amount: u64) {
        abort 0
    }

    spec deposit {
        let addr = address_of(s);
        let pre = old(global<Counter<CoinType>>(addr).amount);
        aborts_if !exists<Counter<CoinType>>(addr);
        ensures global<Counter<CoinType>>(addr).amount == pre + amount;
        ensures publish<Box<CoinType>>(addr, Box<CoinType> { value: pre });
        modifies global<Counter<CoinType>>(addr);
    }

    fun plain(a: address) {
        abort 0
    }

    spec plain {
        ensures exists<Box<u64>>(a);
        ensures remove<Box<u64>>(a);
    }
}
