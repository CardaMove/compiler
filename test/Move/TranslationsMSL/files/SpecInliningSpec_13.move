module NamedAddr::ParenthesisedPremises {
    fun f(a: bool, b: bool, c: bool, n: u64) {}

    spec f {
        aborts_if (a || b) && (c);
        ensures (a || b) ==> n > 0;
        aborts_if (a) && (c);
        ensures (a) ==> n > 0;
        aborts_if (a) && (c || b);
        ensures (a) ==> b && c;
        aborts_if c || (a || b);
        ensures (a || b) && c;
        aborts_if (b) || (!a);
        ensures (!a) && (b);
    }
}
