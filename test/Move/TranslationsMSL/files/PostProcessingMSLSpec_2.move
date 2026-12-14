module NamedAddr::Main {
    use NamedAddr::Lib::{S};
    use NamedAddr::Lib as L;
    use OtherAddr::Other;
    use std::signer::{address_of};
    use aptos_framework::coin::{Self, Coin};
    use aptos_framework::timestamp;

    struct Own has key { s: S, c: Coin<u64>, w: L::W<Own> }

    fun f<CoinType>(account: &signer, a: address) {
        abort 0
    }

    spec f {
        let x = a;
        ensures global<S>(a).v == global<L::W<Self::Own>>(x).s.v;
        ensures exists<Own>(address_of(account));
        ensures exists<Coin<CoinType>>(a);
        ensures exists<coin::CoinStore<CoinType>>(a);
        ensures exists<Other::T>(@NamedAddr);
        aborts_if !exists<timestamp::CurrentTimeMicroseconds>(@aptos_framework);
        aborts_if timestamp::spec_now_seconds() > 0;
    }
}
