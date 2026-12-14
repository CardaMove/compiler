script {
    use NamedAddr::Main::{Own};
    use NamedAddr::Lib;
    use OtherAddr::Other;
    use std::signer;

    const C: u64 = 1;

    fun g(account: &signer) {
        abort 0
    }

    spec g {
        let addr = signer::address_of(account);
        ensures exists<Own>(addr);
        ensures global<Lib::S>(addr).v == C;
        ensures exists<OtherAddr::Other::T>(addr);
    }
}
