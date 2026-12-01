script {
    use aptos_framework::timestamp;
    use aptos_framework::coin::{CoinStore};

    fun main<CoinType>(a: address) {
        abort 0
    }

    spec main {
        let now = timestamp::spec_now_seconds();
        let balance = old(global<CoinStore<CoinType>>(a).coin.value);
        let stored = exists<CoinStore<CoinType>>(a);
        ensures stored;
    }
}
