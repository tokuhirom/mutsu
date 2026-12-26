use Test;

# An undefined value that is read as a string warns, at the line where it is
# read and with the name of its variable. The key of a hash element and the
# text of a substitution did not warn, or named the wrong line.

plan 30;

my @seen;
sub warnings-of(&code) {
    my @messages;
    {
        code();
        CONTROL {
            when CX::Warn {
                @messages.push: .message.lines[0];
                .resume;
            }
        }
    }
    @messages
}

my $named = 'Use of uninitialized value $p of type Any in string context.';
my $p;

{
    my %h;
    is-deeply warnings-of({ %h{$p} = 1 }), [$named], 'a store';
    is-deeply %h, %('' => 1), '... goes to the empty key';
    is-deeply warnings-of({ %h{$p}++ }), [$named], 'a step of an entry that is there';
    is %h{''}, 2, '... steps it';
    is-deeply warnings-of({ %h{$p}:exists }), [$named], ':exists';
    is-deeply warnings-of({ %h{$p}:delete }), [$named], ':delete';
    nok %h, '... deletes the empty key';
}

{
    my %h;
    is-deeply warnings-of({ %h{$p}++ }), [$named, $named], 'a step that makes the entry';
    is %h{''}, 1, '... counts from zero';
}

{
    my %h;
    is-deeply warnings-of({ %h{$p}.push(1) }), [$named, $named], 'a push that makes the entry';
    is-deeply %h{''}, [1], '... pushes to it';
}

{
    my %h;
    is-deeply warnings-of({ my $entry := %h{$p}; $entry = 3 }), [$named, $named], 'a bind to the entry';
    is %h{''}, 3, '... writes through';
}

{
    my %h;
    sub write($entry is rw) { $entry = 4 }
    is-deeply warnings-of({ write(%h{$p}) }), [$named, $named], 'an `is rw` argument';
    is %h{''}, 4, '... writes through';
}

{
    my %h;
    ok warnings-of({ %h{$p}{$p} = 1 }).elems >= 2, 'a nested store warns for both keys';
    is %h{''}{''}, 1, '... and stores';
}

{
    my %objects{Any};
    is-deeply warnings-of({ %objects{$p}++; %objects{$p}.push(1) if False }), [],
        'the key of an object hash is no string';
    is-deeply %objects.keys.List, (Any,), '... and stays a type object';
}

{
    my class Named { method Str { 'named' } }
    my %h;
    is-deeply warnings-of({ %h{Named}++; %h{Named} = %h{Named} + 1 }), [],
        'a class with its own Str does not warn';
    is-deeply %h, %(named => 2), '... and is asked for the key';
}

{
    my $text;
    is-deeply warnings-of({ $text ~~ s/a/b/ }),
        ['Use of uninitialized value $text of type Any in string context.'], 's/// on a variable';
    my @list;
    is-deeply warnings-of({ @list[0] ~~ s/a/b/ }),
        ['Use of uninitialized value @list[0] of type Any in string context.'], 's/// on an element';
    is-deeply warnings-of({ S/a/b/ given $text }),
        ['Use of uninitialized value $text of type Any in string context.'], 'S/// on a given variable';
    my $found = 'ab';
    is-deeply warnings-of({ $found ~~ s/a/$p/ }), [$named], 'the replacement has its own name';
    is $found, 'b', '... and is empty';
}

{
    my grammar G { token TOP { a* } }
    is-deeply warnings-of({ G.subparse(Any) }),
        ['Use of uninitialized value of type Any in string context.'], '.subparse of an undefined value';
    is-deeply warnings-of({ G.subparse(Nil) }), ['Use of Nil in string context'], '.subparse of Nil';
    throws-like { quietly G.parse(Any) }, X::Method::NotFound, method => 'chars',
        '.parse of a value that has no .chars';
    is-deeply warnings-of({ try "x".trans }), [], 'nothing else warns';
}
