script {
    use NamedAddr::IRConversion;
    use std::signer::{address_of};

    fun deposit<CoinType>(s: &signer, amount: u64) {
        abort 0
    }

    spec deposit {
        let addr = address_of(s);
        let pre = global<IRConversion::Counter<CoinType>>(addr).amount;
        let post total = global<IRConversion::Counter<CoinType>>(addr).amount;
        aborts_if !exists<IRConversion::Counter<CoinType>>(addr);
        aborts_if pre + amount > 100;
        ensures total == old(global<IRConversion::Counter<CoinType>>(addr).amount) + amount;
        ensures old(global<IRConversion::Counter<CoinType>>(addr).amount + amount) * 2 == total * 2;
        ensures publish<IRConversion::Box<CoinType>>(addr, IRConversion::Box<CoinType> { value: pre });
        ensures old(old(exists<IRConversion::Box<CoinType>>(addr))) ==> exists<IRConversion::Box<CoinType>>(addr);
        modifies global<IRConversion::Counter<CoinType>>(addr);
    }
}
