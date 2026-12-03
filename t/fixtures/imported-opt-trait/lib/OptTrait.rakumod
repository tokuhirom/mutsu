use nqp;

# A Deps-style trait (#20089): it makes every parameter of the routine
# optional by setting SIG_ELEM_IS_OPTIONAL in each Parameter's `$!flags`,
# mixes a role into the parameter, and wraps the routine so the call gets a
# default for what it left out.
role Injected { method is-injected { True } }

multi trait_mod:<is>(Parameter $p, :$opt!) is export {
    my $f = $p.^attributes.first: *.name eq q"$!flags";
    $f.set_value: $p, $f.get_value($p) +| nqp::const::SIG_ELEM_IS_OPTIONAL;
    $p does Injected
}

multi trait_mod:<is>(Routine $r, :$opt!) is export {
    trait_mod:<is> $_, :opt for $r.signature.params;
    $r.wrap: sub (|c) { c.elems ?? callsame() !! callwith(42) }
}

multi trait_mod:<is>(Routine $r, :$noop!) is export { }
