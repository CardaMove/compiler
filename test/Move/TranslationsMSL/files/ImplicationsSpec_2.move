module NamedAddr::IncludeImplications {
    fun f(a: bool, b: bool, c: bool, n: u64) {}

    spec schema S {
        x: u64;
        c: bool;
        aborts_if c;
        ensures x > 0;
    }

    spec f {
        include a || b ==> S { x: n };
        include c ==> S { x: n + 1 };
    }
}
