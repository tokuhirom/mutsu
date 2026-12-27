use Test;

# `my @_` in a routine without a signature is its parameter declared again.
plan 13;

{
    sub last { my @_ }
    is-deeply last(1, 2).List, (1, 2), 'a routine of nothing but `my @_`';
    sub unread { my @_; 5 }
    is unread(1, 2), 5, 'an `@_` that nothing reads still takes the arguments';
    sub named { my %_ }
    is-deeply named(:a), { :a }, '`my %_`';
    sub assigned { my @_ = 4 }
    is-deeply assigned(1, 2).List, (4,), 'one with an initializer';
    is &last.signature.raku, ':(*@_)', 'the signature';
}
{
    my $s = sub { my @_ };
    is-deeply $s(1).List, (1,), 'an anonymous sub';
    my $b = { my @_ };
    is-deeply $b(1).List, (1,), 'a block';
}

# `state` makes no variable where the scope has one.
{
    sub f { state @_; @_.push(7); @_.List }
    is-deeply f(1), (1, 7), '`state @_` is the parameter';
    is-deeply f(2), (2, 7), '... in the second call too';
    sub g { state %_; %_.keys.List }
    is-deeply g(:a), ('a',), '`state %_`';
    sub h($x is copy) { state $x; $x++; $x }
    is h(1), 2, '`state $x` beside a parameter `$x`';
    is h(5), 6, '... in the second call too';
    sub k { state $n; $n++; $n }
    k();
    is k(), 2, 'any other state variable keeps its value';
}
