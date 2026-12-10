use Test;

# A `my enum`'s keys are lexical: declaring one installs nothing in the
# enclosing package, so a package-qualified spelling of a key still names the
# package's own symbol (HTTP::Request::Supply's `my enum <… Body …>` next to
# its `class Body`, then `$class ~~ HTTP::Request::Supply::Body`).

plan 5;

class HRS {
    class Body { }
    class Body::CL is Body { }
    method qualified {
        my enum <A Body>;
        HRS::Body
    }
    method smartmatch {
        my enum <A Body>;
        my $c = HRS::Body::CL;
        $c ~~ HRS::Body
    }
    method bare {
        my enum <A Body>;
        +Body
    }
}

ok HRS.qualified === HRS::Body, 'a qualified name is the package type, not the my-enum key';
ok HRS.smartmatch, 'smartmatch against the qualified package type';
is HRS.bare, 1, 'the bare name is still the enum key';

module M { our enum <X Y> }
is +M::Y, 1, 'an our-scoped enum key is still installed in its package';

module N { our sub f { my enum <P Q>; +Q } }
is N::f(), 1, 'a my-enum key works inside a module routine';
