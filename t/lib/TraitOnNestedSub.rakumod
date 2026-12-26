unit module TraitOnNestedSub;

role Answering { method CALL-ME(|c) { "role:" ~ c.list.join(",") } }
multi trait_mod:<is>(Routine $r, :$answering!) is export { $r does Answering }

class Inner {
    our sub make($w) is answering { "body" }
    method make-one($w) { make($w) }
}
package Pack {
    our sub make($w) is answering { "body" }
}

our sub of-class($w) { Inner::make($w) }
our sub of-package($w) { Pack::make($w) }
our $at-load is export = Inner::make(0);
