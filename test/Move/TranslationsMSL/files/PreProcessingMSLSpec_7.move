module NamedAddr::PreProcessingMSLLibraryUses {
    use std::signer::{address_of, borrow_address};
    use std::timestamp;
    use aptos_framework::coin::{Self, Coin, CoinStore};
    use aptos_framework::timestamp as clock;

    struct Holder has key {
        held: Coin<u64>
    }

    fun touch(s: &signer) {
        timestamp::now_seconds();
        clock::now_seconds();
        borrow_address(s);
    }

    spec touch {
        ensures exists<coin::CoinStore<u64>>(address_of(s));
    }
}
