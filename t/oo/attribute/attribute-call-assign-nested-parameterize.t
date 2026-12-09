use Test;
use lib 't/lib-attr-call-assign-parameterize';
use AttrParam;

# `has S[Int] $.x .= new` inside a package calls `new` on the type the
# package's `S` names, through its `^parameterize`. The default runs when an
# object is built, outside that package, so the spelling is qualified like the
# attribute's type (#20752).

plan 4;

class Outer {
    class Storage {
        my role Typed[::T] { method request($k) { "request $k " ~ T.^name } }
        method ^parameterize(Mu:U \this, Mu \T) { this.^mixin: Typed[T] }
    }
    has Storage[Int] $.neg .= new;
    has Storage[Str] $.pos .= new();
}

is Outer.new.neg.request(1), 'request 1 Int', 'nested class: the mixin role method is there';
is Outer.new.pos.request(2), 'request 2 Str', 'a second parameterization, with parens';
is AttrParam.new.neg.request(3), 'request 3 Int', 'a module class, used from outside';
is AttrParam.new.neg.^name, 'AttrParam::Storage[Int]', 'the type is the one ^parameterize named';
