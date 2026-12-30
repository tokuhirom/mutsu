use Test;

# A method or a regex that a class body declares is a term when a postfix
# follows its `}`.

plan 39;

{
    my $name;
    class Named { $name = method m { 5 }.name; method n { 6 } }
    is $name, 'm', 'a method call behind a method declaration';
    is Named.m, 5, 'the method is declared';
    is Named.n, 6, 'and so is the next one';
}

{
    my @names;
    sub seen($name) { @names.push: $name }
    class Several {
        @names.push: 'none';
        submethod s { 5 }.name.&seen;
        multi method mm { 5 }.name.&seen;
        my method my-m { 5 }.name.&seen;
        our method our-m { 5 }.name.&seen;
        token t { a }.name.&seen;
        only method o { 5 }.name.&seen;
        method h { 5 }».name.&seen;
        multi regex r { a }.name.&seen;
        method ^meta($) { 5 }.name.&seen;
    }
    is @names.join(' '), 'none s mm my-m our-m t o h r meta', 'every declarator';
    lives-ok { EVAL 'class Spaced { method m { 5 } .name }' }, 'blanks ahead of the postfix';
    is Several.new.s, 5, 'a submethod';
    is Several.mm, 5, 'a multi method';
    is Several.^meta, 5, 'a metamethod';
}

{
    my $answer;
    sub answered($value) { $answer = $value }
    class Called {
        has $.x = 4;
        method get { $!x }(Called.new).&answered;
    }
    is $answer, 4, 'a method called where it is declared reads an attribute';
    is Called.new(x => 7).get, 7, 'and again later';
}

{
    my $private;
    sub answered($value) { $private = $value }
    class Private {
        method !p { 5 }(Private).&answered;
        my $value = method !q { 6 };
        method both { self!p + self!q }
        method value { $value.name }
    }
    is $private, 5, 'a private method called where it is declared';
    is Private.both, 11, 'private methods declared as terms are found';
    is Private.value, 'q', 'their names have no `!`';
}

{
    my @seen;
    sub seen($value) { @seen.push: $value }
    role Shared {
        has $.x = 4;
        method m { $!x }.name.&seen;
        method !p { 5 }(Shared).&seen;
        my $value = method n { 6 };
        method p { self!p }
    }
    class Composed does Shared { }
    is-deeply @seen, ['m', 5], 'methods with a postfix in a role';
    is Composed.new.m, 4, 'the class gets the method';
    is Composed.n, 6, 'and one that initializes a variable';
    is Composed.p, 5, 'and the private one';
}

{
    my @topics;
    sub topic($value) { @topics.push: $value }
    class Lines {
        method m { 5 }
        .&topic given 'topic';
        method n { 6 }
        ;
    }
    is-deeply @topics, ['topic'], 'a call on the next line has the topic';
    is Lines.m + Lines.n, 11, 'and both methods are there';
}

grammar Letters {
    my $name = token letter { a }.name;
    token TOP { <letter>+ }
    method name { $name }
}
is Letters.parse('aa').Str, 'aa', 'a token with a postfix is declared';
is Letters.name, 'letter', 'and is the value';

throws-like 'class Bad { has $.x; method m { $!nope }.name }', X::Attribute::Undeclared,
    'an undeclared attribute in such a method';
throws-like 'class Bad2 { method !p { 5 }.name; method m { self!nope } }', X::Method::NotFound,
    'an undeclared private method beside one';

{
    my %h;
    %h.BIND-KEY('a', my $x) = 5;
    is-deeply %h, {a => 5}, 'an assignment to what BIND-KEY answers';
    is $x, 5, 'reaches the bound variable';
    $x = 6;
    is %h<a>, 6, 'which stays bound';

    my @a;
    @a.BIND-POS(1, my $y) = 5;
    is @a[1], 5, 'an assignment to what BIND-POS answers';
    is $y, 5, 'reaches the bound variable';
    is (@a.BIND-POS(0, my $z) = 7), 7, 'the assignment answers the value';

    my $runs = 0;
    %h.BIND-KEY({ $runs++; 'b' }(), my $w) = 1;
    is $runs, 1, 'the arguments are evaluated once';
    throws-like { %h.BIND-KEY('c', 5) = 6 }, X::Assignment::RO, 'a bound value is refused';

    %h.BIND-KEY('d', my Int $typed);
    throws-like { %h<d> = 'text' }, X::TypeCheck::Assignment,
        'an element bound to a typed variable has its type';
    throws-like { %h.BIND-KEY('e', my Int $i) = 'text' }, X::TypeCheck::Assignment,
        'and so has the container BIND-KEY answers';
    @a.BIND-POS(3, my Int $n);
    throws-like { @a[3] = 'text' }, X::TypeCheck::Assignment, 'and one bound with BIND-POS';

    %h.BIND-KEY('f', my @list) = 4, 5;
    is-deeply @list, [4, 5], 'an array bound to an element is assigned as a whole';
    @a.BIND-POS(4, my %map) = a => 5;
    is-deeply %map, %(a => 5), 'and so is a hash';
}

{
    class Within {
        method outer { my $m = method inner { 7 }; $m.name }
        method calls { my $m = method !hidden { 8 }; self!hidden }
    }
    role WithinRole { method outer { (method inner { 7 }).name } }
    class DoesWithin does WithinRole { }
    is Within.outer, 'inner', 'a method declared in the body of a method';
    is Within.calls, 8, 'a private one';
    is DoesWithin.outer, 'inner', 'in the body of a method of a role';
}
