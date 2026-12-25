use Test;

# `my $.x` inside a method declares a lexical and generates an accessor
# method returning it; it is not an attribute declaration (#20845).

plan 15;

{
    class C {
        has $.a is rw = 1;
        method m {
            my $.a = 5;
            is $.a, 5, '$.a reads the generated accessor';
            is self.a, 5, 'self.a reads the lexical';
            is $!a, 1, '$!a still reads the attribute';
        }
    }
    my $c = C.new;
    $c.m;
    is $c.a, 5, 'the generated accessor wins over the attribute accessor';
}

{
    class D {
        method m($v) { my $.b = $v; $.b }
        method n { self.b }
    }
    is D.new.n.raku, 'Any', 'the accessor exists before the method ran';
    D.new.m(3);
    is D.new.n, 3, 'the accessor closes over the latest run';
    D.new.m(4);
    is D.new.n, 4, 'a later run replaces it';
}

{
    class J { method m { my $v = 5; method b { $v } } }
    is J.new.b.raku, 'Any', 'so does a method written in a method';
}

{
    class E { method m { my $.b = 3 } }
    my $e = E.new;
    is $e.m, 3, 'the declaration yields the lexical after installing the accessor';
    $e.b = 9;
    is $e.b, 9, 'the generated accessor is rw';
}

{
    class F {
        method m { my @.list = 3, 4; my %.map = a => 1; my Int $.typed }
    }
    my $f = F.new;
    $f.m;
    is-deeply $f.list, [3, 4], 'an @-sigiled declaration';
    is-deeply $f.map, {a => 1}, 'a %-sigiled declaration';
    is $f.typed.raku, 'Int', 'a typed declaration starts as its type object';
}

ok Q{class G { method m { my $.a = 5; say $.a } }}.AST.DEPARSE.contains('my $.a = 5;'),
    'the RakuAST view renders the declaration as written';
unlike Q{class H { method m { my $.a = 5 } }}.AST.DEPARSE, /'lexical-accessor#'/,
    'the RakuAST view omits the generated tail read';
