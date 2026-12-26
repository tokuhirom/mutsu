use Test;

# A code object, a regex or Nil as the key of a plain hash is its `.Str`, with
# the warning that goes with it, on every kind of access.

plan 17;

sub warned(&code) {
    my @said;
    my $value = do { CONTROL { when CX::Warn { @said.push(.message); .resume } }; code() };
    $value, @said
}

my $code-key = /'object coerced to string (please use .gist or .raku to do that)'/;

sub check(Str $what, &code, $value, $warning = $code-key) {
    my ($got, $said) = warned(&code);
    is-deeply $got, $value, "$what: value";
    ok $said && $said[0] ~~ $warning, "$what: warning";
}

check 'store under a Sub', { my %h; %h{&say} = 1; %h.keys.join('|') }, 'say';
check 'store under a WhateverCode', { my %h; %h{* + 1} = 1; %h.keys.raku }, '("",).Seq';
check 'store under a regex', { my %h; %h{/a/} = 1; %h.keys.raku }, '("",).Seq';
check 'store under Nil', { my %h; %h{Nil} = 1; %h.keys.raku }, '("",).Seq', /'Use of Nil in string context'/;
check 'read', { my %h = say => 2; %h{&say} }, 2;
check 'delete', { my %h = say => 3; %h{&say}:delete }, 3;
check 'a nested store', { my %h; %h<a>{&say} = 4; %h<a><say> }, 4;
check 'a hash in a scalar', { my $h = {}; $h{&say} = 5; $h<say> }, 5;

my %object{Any};
%object{&say} = 1;
ok %object.keys[0] === &say, 'an object hash keeps the code object';
