module NamedAddr::PolymorphismMSL {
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
        ensures publish<Box<Counter<CoinType>>>(addr, Box<Counter<CoinType>> { value: Counter<CoinType> { amount: pre } });
        modifies global<Counter<CoinType>>(addr);
    }

    fun plain(a: address) {
        abort 0
    }

    spec plain {
        ensures global<Box<u64>>(a).value == old(global<Box<u64>>(a).value);
        ensures remove<Box<u64>>(a);
        modifies global<Box<u64>>(a);
    }
}
