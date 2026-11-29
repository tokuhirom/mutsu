use Test;

plan 12;

# `my $x = <expr>` in a hot loop body (the JIT's `SetLocalDecl` shim and the
# interpreter arm share `exec_set_local_decl_op`, which asks the env-free
# declaration lane first). Each shape below must store exactly as the general
# declaration store does.

class Dog { has $.name; has $.legs; method describe() { "$!name/$!legs" } }

# Objects and strings declared fresh every iteration.
{
    my $sum = 0;
    for 1..500 -> $i {
        my $d = Dog.new(name => "Rex", legs => 4);
        my $s = $d.describe;
        $sum += $s.chars;
    }
    is $sum, 500 * 5, 'object and string declarations in a loop body';
}

# A closure captures each iteration's own fresh variable.
{
    my @subs;
    for 1..300 -> $i {
        my $v = "v$i";
        @subs.push: { $v };
    }
    is @subs[0](), 'v1', 'the first closure sees its own iteration';
    is @subs[299](), 'v300', 'the last closure sees its own iteration';
}

# A declaration whose initializer is an aggregate stays itemized.
{
    my $n = 0;
    for 1..300 -> $i {
        my $a = [1, 2, $i];
        $n += $a.elems;
        $n++ for $a;
    }
    is $n, 300 * 4, 'an array in a $ declaration is one item';
}

# A typed declaration still checks the value.
{
    my $ok = 0;
    for 1..300 -> $i {
        my Str $s = "x$i";
        $ok++ if $s.starts-with('x');
    }
    is $ok, 300, 'a typed declaration in a loop body';
    throws-like { for 1..300 -> $i { my Int $n = "nope" } }, X::TypeCheck::Assignment,
        'a wrongly typed initializer still dies';
}

# `state` declarations keep their value across iterations.
{
    my $last;
    for 1..300 -> $i {
        state $count = 0;
        $count++;
        $last = $count;
    }
    is $last, 300, 'a state declaration is initialized once';
}

# A declaration that a nested named sub writes keeps sharing its cell.
{
    my $total = 0;
    for 1..300 -> $i {
        my $x = $i;
        sub bump-x() { $x++ }
        bump-x();
        $total += $x;
    }
    is $total, (2..301).sum, 'a named sub writes the declared variable';
}

# An initializer that reads the variable being declared sees a fresh one.
{
    my $seen = 0;
    for 1..300 -> $i {
        my $x = 5;
        $seen++ if $x == 5;
    }
    is $seen, 300, 'each iteration starts from its initializer';
}

# Attribute stores in a method body are not declarations.
{
    class Counter {
        has $!n = 0;
        method bump() { for 1..300 { my $step = 1; $!n += $step }; $!n }
    }
    is Counter.new.bump, 300, 'a declaration next to an attribute store';
}

# An `is default` declaration still answers its default for Nil.
{
    my $got = 0;
    for 1..300 -> $i {
        my $d is default(7) = Nil;
        $got += $d;
    }
    is $got, 300 * 7, 'an is default declaration';
}

# A dynamic declaration is visible to a called routine.
{
    sub peek() { $*DEPTH }
    my $sum = 0;
    for 1..300 -> $i {
        my $*DEPTH = $i;
        $sum += peek();
    }
    is $sum, (1..300).sum, 'a dynamic declaration in a loop body';
}
