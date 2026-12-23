use Test;

# An element of a list literal is the variable's own container; a value next
# to it has none (#23107).

plan 26;

{
    my $u = 1;
    is ($u, 1)[0].VAR.name, '$u', 'an element knows its variable';
    my $l := ($u, 2);
    is $l[0].VAR.name, '$u', 'also through a bound list';
    is ($u, 1)[0].VAR.default.raku, 'Any', '.VAR.default of an element';
    my Int $d is default(4);
    is ($d, 1)[0].VAR.default, 4, 'and of one with a default';
}

{
    my $u = Int;
    my @names;
    for $u, 1 { @names.push: .VAR.name; last }
    is @names, ['$u'], 'the topic of `for` is the variable';
}

{
    my @a = 1, 2;
    my @names;
    for @a[0], 3 { @names.push: .VAR.name; last }
    is @names, ['@a'], 'an array element in a list names the array';
}

{
    my $u = 1;
    for $u, 2 { $_ = 9; last }
    is $u, 9, 'assigning the topic of a mixed list writes the variable';
}

{
    my $u = 1;
    throws-like { for $u, 2 { $_ = 9 } }, Exception, 'the bare item is refused';
    is $u, 9, 'after the variable was written';
}

{
    my $u = 1;
    for $u, 2 -> $x is rw { $x = 9; last }
    is $u, 9, '`is rw` aliases the variable';
    throws-like { for $u, 2 -> $x is rw { $x = 8 } }, X::Parameter::RW,
        '`is rw` refuses the bare item';
    is $u, 8, 'after the variable was written';
    throws-like { for 2, $u -> $x is rw { $x = 7 } }, X::Parameter::RW,
        'also when the bare item comes first';
    is $u, 8, 'and nothing was written';
}

{
    my $u = 1;
    throws-like { for $u, 2 -> $x is rw, $y is rw { $x = 9 } }, X::Parameter::RW,
        'one of several `is rw` parameters refuses the bare item';
    for $u, 2 -> $x is rw, $y { $x = 9 }
    is $u, 9, 'a plain parameter takes it';
}

{
    my $u = 1;
    ($u, 2).map({ $_ = 9 if $_ == 1 }).sink;
    is $u, 9, '.map writes the variable';
    throws-like { ($u, 2).map({ $_ = 7 }).sink }, Exception, '.map refuses the bare item';
}

sub warned(&code) {
    my @said;
    {
        code();
        CONTROL { when CX::Warn { @said.push: .message; .resume } }
    }
    @said.join('|')
}

{
    my $u = Int;
    like warned({ ($u, 1).map({ .Str }).sink }), /'$u'/, 'a warning in .map names the variable';
    like warned({ for $u, 1 { my $s = "$_"; last } }), /'$u'/, 'so does one in `for`';
    my $l := ($u, 1);
    like warned({ my $s = $l[0].Str }), /'$u'/, 'and one about a subscript';
}

{
    my $u = 1;
    my $seen;
    { $seen = .VAR.name }($u);
    is $seen, '$u', 'the topic of a called block names its argument';
}

{
    my $u;
    is warned({ my $s = sum(($u, 1)) }).contains('$u'), True, '`sum` names the variable';
}

{
    my @a = Int, 1;
    my $u = 1;
    my $n = 0;
    for $u, @a[1], 3 { $n++; $_++ if $n < 3 }
    is $u, 2, 'a variable beside an element';
    is @a[1], 2, 'and the element';
    is $n, 3, 'every item was seen';
}
