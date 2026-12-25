use Test;

# A block or pointy block whose body ends with a captured variable, assigns
# one, or both, called through the variable that holds it (ADR-23784, #17497).

plan 52;

# The value of a captured variable, and its container.
{
    sub ret($x) { my &f = { $x }; f() }
    is (ret($_) for 1..4), '1 2 3 4', '{ $x } of a parameter';
    sub ret-pointy($x) { my &f = -> { $x }; f() + f }
    is (ret-pointy($_) for 1..3), '2 4 6', '-> { $x } of a parameter';
    sub ret-arg($x) { my &f = -> $y { $x }; f(9) }
    is ret-arg(3), 3, '-> $y { $x } reads the capture, not the argument';

    my $k = 5;
    my &g = { $k };
    my $alias := g();
    $alias = 6;
    is $k, 6, 'the block hands out the container of its variable';
    $k = 7;
    is g(), 7, 'and reads what was assigned after it was made';
    sub inc($n is rw) { $n++ }
    inc(g());
    is $k, 8, 'an `is rw` parameter reaches the variable';
    my $copy = g();
    $copy = 1;
    is $k, 8, 'an assignment from the call copies';

    my $list = (1, 2);
    my &l = { $list };
    is l().raku, '$(1, 2)', 'a list in the variable stays an item';
    is l().elems, 2, 'with its elements';
}

# The closure's own variable, not a same-named one of its caller.
{
    sub make($v) { my $b = { $v }; $b }
    sub call-it(&c) { my $v = 'caller'; my $r = c(); "$r/$v" }
    is call-it(make('own')), 'own/caller', 'a same-named variable of the caller is not read';
    sub counter { my $n = 0; my $b = { $n++ }; $b }
    sub bump(&c) { my $n = 100; c(); c(); $n }
    my $c = counter();
    is bump($c), 100, 'nor written';
    is $c(), 2, 'the closure counts in its own';
    my $d = counter();
    is $d(), 0, 'another call of its maker has another';
    is $c(), 3, 'and the first goes on';
}

# Assignments.
{
    my $k = 0;
    my &set = -> $y { $k = $y };
    is set(4), 4, 'an assignment answers the variable';
    is $k, 4, 'and stores into it';
    my &post = { $k++ };
    is post(), 4, '$k++ answers the old value';
    is $k, 5, 'and increments';
    my &pre = { ++$k };
    is pre(), 6, '++$k answers the new one';
    my &dec = { $k-- };
    dec();
    is $k, 5, '$k--';
    my &pre-dec = { --$k };
    is pre-dec(), 4, '--$k';
    my &add = -> $n { $k += $n };
    is add(10), 14, '$k += $n';
    is $k, 14, 'stores';
    my &cat = -> $s { $k ~= $s };
    cat('x');
    is $k, '14x', '$k ~= $s';
    my &both = -> $n { my $old = $k; $k = $n; $old };
    is both(1), '14x', 'a read, a `my` and a store in one body';
    is $k, 1, 'stored';
    my $r := set(8);
    $r = 9;
    is $k, 9, 'the value of the assignment is the variable';
}

# A type and a readonly variable are checked as elsewhere.
{
    my Int $i = 1;
    my &set = -> $y { $i = $y };
    set(2);
    is $i, 2, 'a typed variable takes a value of its type';
    throws-like { set('a') }, X::TypeCheck::Assignment, 'and refuses another';
    is $i, 2, 'it keeps its value';
    sub ro($p) { my &w = { $p = 1 }; w() }
    dies-ok { ro(5) }, 'a parameter is not assignable';
    sub ro-inc($p) { my &w = { $p++ }; w() }
    dies-ok { ro-inc(5) }, 'nor incremented';
    my $u;
    my &v = { $u };
    nok v().defined, 'an undefined variable';
    my &inc-u = { $u++ };
    inc-u(); inc-u();
    is v(), 2, 'incremented from there';
}

# Recursion, loops and nesting.
{
    my @c;
    for 1..3 -> $i { my $n = $i * 10; @c.push({ $n++ }) }
    .() for @c;
    is @c.map({ $_() }).join(','), '11,21,31', 'each iteration has its variable';

    my $depth = 0;
    my &down = -> $n { $depth++; $n > 0 ?? down($n - 1) !! $depth };
    is down(5), 6, 'a recursive block';

    my $o = 1;
    my &outer = { my &inner = { $o += 1 }; inner(); inner(); $o };
    is outer(), 3, 'a block in a block';
}

# The topic of a bare block.
{
    given 'topic' {
        my $x = 1;
        my &f = { $x };
        is f(), 1, 'a block that does not mention the topic';
        is $_, 'topic', 'leaves it';
        my &t = { $_ };
        is t(), 'topic', 'one that reads it sees the enclosing one';
        is t('arg'), 'arg', 'or its argument';
    }
    my &none = { 42 };
    is none(), 42, 'a constant block';
    is none('ignored'), 42, 'takes one argument';
}

# What a routine called from a bare block sees of it, and a handler's topic.
{
    sub topic-of-caller { CALLER::<$_> }
    throws-like { topic-of-caller() }, X::Caller::NotDynamic,
        'a bare block has a `$_` of its own, which is not dynamic';
    sub typed-topic(Int $_ is copy) { $_ = 'str'; 'assigned' }
    sub handled(&c) { c(); CATCH { default { my $ex := $_; return $ex.^name } } }
    is handled({ typed-topic(1) }), 'X::TypeCheck::Assignment',
        'the type of a `$_` parameter does not reach the handler';
    is handled(-> { typed-topic(1) }), 'X::TypeCheck::Assignment',
        'nor through a pointy block';
    sub direct { typed-topic(1); CATCH { default { my $ex := $_; return $ex.^name } } }
    is direct(), 'X::TypeCheck::Assignment', 'nor from a routine called directly';
}

# Values that are more than a plain scalar.
{
    my $held = [1, 2];
    my &arr = { $held };
    arr().push(3);
    is $held.elems, 3, 'an array in the variable is the same array';
    my &set = -> $v { $held = $v };
    set({ a => 1 });
    is-deeply $held, { a => 1 }, 'a hash is assigned';
    set(Nil);
    nok $held.defined, 'Nil resets the variable';
    set(5);
    is arr(), 5, 'and it takes a number again';
    my @seen = (^3).map({ set($_); arr() });
    is @seen.join(','), '0,1,2', 'called from a loop';
}
