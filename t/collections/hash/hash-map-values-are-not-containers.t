use Test;

# #19816: a `Map`, and a hash that stores bare values (a slurpy `*%_`), has no
# element containers. A `for` over its `.values` binds the values themselves,
# as rakudo's `nqp::iterval` does: assigning to the topic dies instead of
# writing into the Map, `.VAR` is the value's own type, and an `<->` parameter
# has no container to bind. An ordinary Hash's `.values` still alias.

plan 8;

{
    my %h is Map = a => 1;
    throws-like { for %h.values { $_ = 5 } }, Exception, message => /'immutable value'/,
        'assigning to a Map value topic dies';
    is %h<a>, 1, '... and leaves the Map alone';
    my @types;
    for %h.values { @types.push: .VAR.^name }
    is-deeply @types, ['Int'], 'a Map value topic is the value, not a Scalar';
    throws-like { for %h.values <-> $v { $v = 2 } }, Exception,
        message => /'writable container'/,
        'an <-> parameter has no Map value container to bind';
}

{
    sub assign-slurpy(*%_) { for %_.values { $_ = 5 }; %_ }
    throws-like { assign-slurpy(a => 1) }, Exception, message => /'immutable value'/,
        'assigning to a slurpy hash value topic dies';
}

{
    my %h is Map = a => [1];
    for %h.values { .push: 2 }
    is-deeply %h<a>, [1, 2], 'a container held by a Map value is still mutable';
}

{
    my %h = a => 1;
    for %h.values { $_ = 5 }
    is %h<a>, 5, 'an ordinary Hash value topic still writes the hash';
    for %h.values <-> $v { $v = 7 }
    is %h<a>, 7, '... and so does an <-> parameter';
}
