use Test;

# Captures, signatures, versions and code objects as values (#24976).

plan 7;

subtest 'a Capture as a set or a number' => {
    plan 8;
    is \((1, 2)).Set.elems, 1, 'a list is one element of the Set';
    is \((1, 2), 3).SetHash.elems, 2, 'SetHash';
    is \((1, 2), 3).Bag.elems, 2, 'Bag';
    is \((1, 2), 3).BagHash.elems, 2, 'BagHash';
    is \([1, 2], 3, 3).Mix.elems, 2, 'Mix';
    is \((1, 2), 3).MixHash.elems, 2, 'MixHash';
    ok \(1, 2) == 2, '==';
    my $c = \(1, :a);
    is $c{*}.tail, True, 'whatever subscript';
}

subtest 'a literal as a return value' => {
    plan 8;
    is :(--> 5).raku, ':( --> 5)', 'signature literal';
    is :(--> 5).returns, 5, 'returns';
    is :($a --> 5).raku, ':($a --> 5)', 'with a parameter';
    is :(--> Int).returns.raku, 'Int', 'a type';
    sub t(--> True) { }
    is &t.signature.raku, ':( --> Bool::True)', 'True';
    cmp-ok &t.signature.returns, '===', True, 'returns True';
    sub s(--> 'x') { }
    is &s.signature.raku, ':( --> "x")', 'a string';
    sub p(--> pi) { }
    is &p.signature.returns, pi, 'pi';
}

subtest 'cando with a coercion' => {
    plan 4;
    sub f(Int(Str) $a) { $a }
    is &f.cando(\(1)).elems, 1, 'a value of the target type';
    is &f.cando(\('1')).elems, 1, 'a value of the source type';
    is &f.cando(\(1.5)).elems, 0, 'another value';
    sub g(Int() $a) { $a }
    is &g.cando(\(1.5)).elems, 1, 'any source';
}

subtest 'a * in a Version' => {
    plan 5;
    is Version.new('1.0.a*').parts.raku, '(1, 0, "a", "*")', 'after letters';
    is Version.new('**').parts.elems, 2, 'two of them';
    is Version.new('1*').parts.elems, 2, 'after a number';
    ok Version.new('1.2') ~~ Version.new('1*'), 'matches';
    ok v1.2.3 ~~ v1.2.*, 'with a dot';
}

subtest 'leave of code that does not run' => {
    plan 3;
    throws-like { my &b = { 1 }; b.leave }, X::Method::NotFound, 'the value of a call';
    throws-like { { 1 }.leave }, X::Method::NotFound, 'a block';
    throws-like { sub { 1 }.leave }, X::NYI, 'a sub';
}

subtest 'fire_phasers' => {
    plan 3;
    my @l;
    my $b = { ENTER { @l.push('e') }; LEAVE { @l.push('l') }; 1 };
    $b.fire_phasers('ENTER');
    is @l.join, 'e', 'ENTER';
    $b.fire_phasers('LEAVE');
    is @l.join, 'el', 'LEAVE';
    lives-ok { { 1 }.fire_phasers('ENTER') }, 'without phasers';
}

subtest 'a Capture keeps its other reads' => {
    plan 2;
    is \(1, 2)[*-1], 2, 'from the end';
    is \(1, :a).elems, 1, 'elems counts the positionals';
}
