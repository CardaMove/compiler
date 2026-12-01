module NamedAddr::PreProcessingMSLLibraryUses {
    use std::signer::{address_of};
    use aptos_framework::coin::{Self, Coin};

    struct Holder has key {
        held: Coin<u64>
    }

    spec touch {
        ensures exists<coin::CoinStore<u64>>(address_of(s));
    }
}
