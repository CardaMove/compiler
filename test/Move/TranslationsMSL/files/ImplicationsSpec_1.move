module NamedAddr::Implications {
    fun f(a: bool, b: bool, c: bool, flag: bool, x: u64) {}

    spec f {
        ensures !(a) || b;
        ensures !(a || b) || c;
        ensures !(!(a) || b) || c;
        ensures !(a) || (!(b) || c);
        aborts_if !(a && b) || c;
        let l = !(flag) || x > 0;
        ensures l;
        ensures !(!(a) || b) && c;
    }

    spec schema S {
        p: bool;
        ensures !(p) || p;
    }
}
