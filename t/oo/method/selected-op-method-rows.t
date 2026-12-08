use Test;

# ADR-11276 §9.218: the rows of `Buf`'s mutators, `Promise`'s chaining
# methods, `Code`/`Signature`'s `arity`/`count` and `Code`'s precedence
# methods pass their selected operation to the shared implementation. Each
# answer is checked through a literal name, a dynamic name (`."$name"()`) and,
# where it applies, a receiver with no binding.

plan 8;

subtest 'Buf mutators on a named buffer', {
    plan 9;
    my $b = Buf.new(1, 2, 3);
    $b.push(4);
    is-deeply $b.list, (1, 2, 3, 4), 'push';
    $b.append(5, 6);
    is-deeply $b.list, (1, 2, 3, 4, 5, 6), 'append';
    $b.unshift(0);
    is-deeply $b.list, (0, 1, 2, 3, 4, 5, 6), 'unshift';
    $b.prepend(8, 9);
    is-deeply $b.list, (8, 9, 0, 1, 2, 3, 4, 5, 6), 'prepend';
    is $b.pop, 6, 'pop answers the last element';
    is $b.shift, 8, 'shift answers the first element';
    is-deeply $b.splice(1, 2).list, (0, 1), 'splice answers the removed elements';
    is-deeply $b.list, (9, 2, 3, 4, 5), 'splice removed them';
    $b.reallocate(2);
    is-deeply $b.list, (9, 2), 'reallocate';
}

subtest 'Buf mutators through a dynamic name', {
    plan 4;
    my $b = Buf.new(1, 2);
    for <push append> -> $m { $b."$m"(7) }
    is-deeply $b.list, (1, 2, 7, 7), 'push and append';
    for <unshift prepend> -> $m { $b."$m"(0) }
    is-deeply $b.list, (0, 0, 1, 2, 7, 7), 'unshift and prepend';
    my $m = 'pop';
    is $b."$m"(), 7, 'pop';
    $m = 'shift';
    is $b."$m"(), 0, 'shift';
}

subtest 'Buf mutators on a receiver with no binding', {
    plan 4;
    is-deeply Buf.new(1, 2).append(3).list, (1, 2, 3), 'append answers the grown copy';
    is-deeply Buf.new(1, 2).prepend(0).list, (0, 1, 2), 'prepend answers the grown copy';
    is Buf.new(1, 2, 3).pop, 3, 'pop answers the element';
    is-deeply Buf.new(1, 2, 3).splice(1).list, (2, 3), 'splice answers the removed elements';
}

subtest 'Buf mutator errors name the method', {
    plan 4;
    my $b = Buf.new;
    throws-like { $b.pop }, X::Cannot::Empty, action => 'pop', 'pop of an empty Buf';
    throws-like { $b.shift }, X::Cannot::Empty, action => 'shift', 'shift of an empty Buf';
    my $blob = Blob.new(1);
    throws-like { $blob.push(2) }, X::Multi::NoMatch, 'push on a Blob';
    throws-like { $b.push('a') }, X::TypeCheck, 'a Str element';
}

subtest 'Promise then / andthen / orelse', {
    plan 6;
    my $kept = Promise.kept(42);
    my $broken = Promise.broken('oops');
    is $kept.then({ .result + 1 }).result, 43, 'then on a kept promise';
    is $broken.then({ .status }).result, Broken, 'then on a broken promise';
    is $kept.andthen({ .result * 2 }).result, 84, 'andthen runs on a kept promise';
    is $broken.andthen({ 1 }).status, Broken, 'andthen propagates a broken one';
    is $broken.orelse({ 'rescued' }).result, 'rescued', 'orelse runs on a broken promise';
    my $m = 'orelse';
    is $kept."$m"({ 0 }).result, 42, 'orelse through a dynamic name propagates a kept one';
}

subtest 'arity and count of code objects', {
    plan 10;
    sub two($a, $b, $c?) { }
    sub slurpy($a, *@r) { }
    is &two.arity, 2, 'Sub.arity';
    is &two.count, 3, 'Sub.count';
    is &slurpy.count, Inf, 'a slurpy count is Inf';
    is -> $x, $y { }.arity, 2, 'Block.arity';
    my $m = 'count';
    is &two."$m"(), 3, 'count through a dynamic name';
    is &two.signature.arity, 2, 'Signature.arity';
    is &two.signature.count, 3, 'Signature.count';
    is /a/.arity, 1, 'a regex value has its invocant as arity';
    is /a/.count, 1, 'a regex value has its invocant as count';
    multi m($a) { }
    multi m($a, $b, $c) { }
    is &m.count, Inf, "a multi dispatcher answers its proto's count";
}

subtest 'precedence of an operator routine', {
    plan 6;
    sub infix:<my-op>($a, $b) is equiv(&infix:<+>) { $a + $b }
    is &infix:<my-op>.prec<prec>, &infix:<+>.prec<prec>, 'prec';
    is &infix:<my-op>.precedence, &infix:<+>.prec<prec>, 'precedence';
    is &infix:<my-op>.associative, 'left', 'associative';
    is &infix:<+>.associative, 'left', 'a built-in operator';
    my $m = 'precedence';
    is &infix:<my-op>."$m"(), &infix:<+>.prec<prec>, 'precedence through a dynamic name';
    sub plain { }
    is &plain.precedence, '', 'a routine that is no operator';
}

subtest 'is-implementation-detail', {
    plan 3;
    sub hidden is implementation-detail { }
    sub shown { }
    ok &hidden.is-implementation-detail, 'a routine marked implementation-detail';
    nok &shown.is-implementation-detail, 'an ordinary routine';
    my $m = 'is-implementation-detail';
    ok &hidden."$m"(), 'through a dynamic name';
}
