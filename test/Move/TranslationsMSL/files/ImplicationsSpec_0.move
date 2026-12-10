module NamedAddr::Implications {
    fun f(a: bool, b: bool, c: bool, flag: bool, x: u64) {}

    spec f {
        ensures a ==> b;
        // Already parenthesised premise: not wrapped again
        ensures (a || b) ==> c;
        // Left-associative: `(a ==> b) ==> c`
        ensures a ==> b ==> c;
        ensures a ==> (b ==> c);
        aborts_if a && b ==> c;
        let l = flag ==> x > 0;
        ensures l;
        ensures !(a ==> b) && c;
    }

    // Schema blocks are rewritten too
    spec schema S {
        p: bool;
        ensures p ==> p;
    }
}
