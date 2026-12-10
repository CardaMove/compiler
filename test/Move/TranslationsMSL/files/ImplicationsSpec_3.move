module NamedAddr::IncludeImplications {
    fun f(a: bool, b: bool, c: bool, n: u64) {}

    spec f {
        aborts_if (a || b) && (c);
        ensures !(a || b) || n > 0;
        aborts_if (c) && (c);
        ensures !(c) || (n + 1) > 0;
    }
}
