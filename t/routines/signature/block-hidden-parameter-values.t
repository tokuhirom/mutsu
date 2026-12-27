use Test;

# The elements of a block's `@_` are what the block was given: a plain value
# has no container to write to, and `%_` holds the named arguments only.

sub message(&code) { try { code(); return 'lived' }; $!.message.lines.head }
sub refused(&code, $what) {
    like message(&code), /^ 'Cannot ' [assign | modify | 'resolve caller postfix:<++>'] /, $what;
}

refused { if 5 { @_[0] = 7 } }, 'if';
refused { unless 0 { @_[0] = 7 } }, 'unless';
refused { with 5 { @_[0] = 7 } }, 'with';
refused { given 5 { @_[0] = 7 } }, 'given';
refused { for 1, 2 { @_[0]++ } }, 'for';
refused { for 1, 2 -> *@a { @a[0] = 7 } }, 'for with a slurpy parameter';

{
    my $x = 3;
    my @r;
    if $x { @_[0] = 7; @r.push: @_[0] }
    given $x { @_[0] = 8; @r.push: @_[0] }
    my @x = 5, 6;
    for @x { @_[0] = 9; @r.push: @_[0] }
    given @x[0] { @_[0] = 4; @r.push: @_[0] }
    is @r.join(' '), '7 8 9 9 4', 'an element made from a container has one of its own';
    is "$x @x[]", '3 5 6', 'which is not the one of the variable';
}
is do { my @r; if 5 { @_.push(3); @r = @_ }; @r.join(' ') }, '5 3', 'the array itself can grow';

refused-named(q[{ %_ } given 5]);
refused-named(q[{ %_ } for 1]);
sub refused-named($code) {
    like message({ $code.EVAL }), /'Too many positionals passed'/, "$code gets an argument it does not take";
}
is do { my $n = 0; { %_; $n++ } while $n < 2; $n }, 2, '{ %_ } while ... is given nothing';

done-testing;
