use Test;

# A block that takes no arguments refuses `@_`, `%_` and `$^a` while the
# program is compiled (#24108).

plan 5;

sub refused(Str $code, Str $what) {
    throws-like { "$code; 1".EVAL }, X::Placeholder::Block, $what;
}

subtest 'blocks of control constructs' => {
    plan 5;
    refused 'sub f { default { say @_ } }', 'default';
    refused 'default { say @_ }', 'default in the mainline';
    refused 'sub f { CATCH { default { say @_ } } }', 'default in CATCH';
    refused 'sub f { CATCH { say @_ } }', 'CATCH';
    refused 'sub f { CONTROL { say $^a } }', 'CONTROL';
}

subtest 'phasers and prefixes' => {
    plan 4;
    refused 'sub f { ENTER { say @_ } }', 'ENTER';
    refused 'sub f { LEAVE { say %_ } }', 'LEAVE';
    refused 'sub f { quietly { say @_ } }', 'quietly';
    refused 'sub f { sink { say $^a } }', 'sink';
}

subtest 'a body of a class and a block in a string' => {
    plan 2;
    refused 'sub f { my class A { say @_ } }', 'class';
    refused 'sub f { "{ @_ }" }', 'block in a string';
}

subtest 'what the routine reads itself is a variable there' => {
    plan 3;
    sub in-string { my $n = @_.elems; "$n { @_.join: '-' }" }
    is in-string(1, 2), '2 1-2', 'in a string';
    sub in-leave { my @seen = @_; LEAVE { @seen.push: @_.elems }; @seen }
    is in-leave(1, 2).elems, 3, 'in LEAVE';
    sub in-default { given @_[0] { default { @_.elems } } }
    is in-default(4, 5), 2, 'in default';
}

subtest 'the arguments of a block called where it is written' => {
    plan 6;
    my @got;
    { @got.push: @_.WHAT.^name }(1);
    is @got[0], 'Array', '@_ is an Array';
    { @_ = 7, 8; @got = @_ }(1);
    is-deeply @got, [7, 8], 'a list assigned to it';
    { @_.push: 3; @got = @_ }(1);
    is-deeply @got, [1, 3], 'an element pushed to it';
    dies-ok { { @_[0] = 7 }(1) }, 'the element of a literal is not assignable';
    { @got = $^a + $^b }(3, 4);
    is-deeply @got, [7], 'placeholders';
    $_ = 3;
    given $_ { $_ = 7 }
    is $_, 7, '`given $_` binds the outer topic itself';
}
