module NamedAddr::ParenthesisedPremises {
    fun f(a: bool, b: bool, c: bool, n: u64) {}

    spec schema S {
        x: u64;
        c: bool;
        aborts_if c;
        ensures x > 0;
    }

    spec schema T {
        y: bool;
        z: bool;
        aborts_if z || y;
        ensures y && z;
    }

    spec f {
        // `a || b` must be parenthesised when copied into the members of S
        include a || b ==> S { x: n };
        // Already parenthesised: not wrapped again
        include (a) ==> S { x: n };
        // The condition `z || y` must be parenthesised under the `&&` of the premise
        include a ==> T { y: b, z: c };
        // Operator arguments are parenthesised where they replace a variable; names are not
        include T { y: a || b, z: c };
        include T { y: !a, z: (b) };
    }
}
