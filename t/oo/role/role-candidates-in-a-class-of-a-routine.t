use v6;
use Test;

# #25974: of the `my role`s of one name in the body of a class, only the first
# was a candidate where the class is declared in a routine.

plan 6;

sub declared-in-a-sub() {
    class In::Sub {
        my role Command[Str $name] { method what() { "one $name" } }
        my role Command[Str $name, Str $check] { method what() { "two $name $check" } }
        my role Command[Str $name, &after] { method what() { "three " ~ after($name) } }

        our sub one()   { (1 but Command['a']).what }
        our sub two()   { (1 but Command['a', 'b']).what }
        our sub three() { (1 but Command['a', *.uc]).what }
    }
    (In::Sub::one(), In::Sub::two(), In::Sub::three())
}
is-deeply declared-in-a-sub(), ('one a', 'two a b', 'three A'), 'in a sub';

sub evaluated-in-a-sub() {
    EVAL q:to/CODE/;
        class In::Eval {
            my role Command[Str $name] { method what() { "one $name" } }
            my role Command[Str $name, &after] { method what() { "two " ~ after($name) } }
            our sub one() { (1 but Command['a']).what }
            our sub two() { (1 but Command['a', *.uc]).what }
        }
        (In::Eval::one(), In::Eval::two())
        CODE
}
is-deeply evaluated-in-a-sub(), ('one a', 'two A'), 'in an EVAL in a sub';

sub used-by-a-statement() {
    my @seen;
    class In::Statement {
        my role Command[Str $name] { method what() { "one $name" } }
        my role Command[Str $name, Int $n] { method what() { "two $name $n" } }
        @seen.push: (1 but Command['a', 5]).what;
        @seen.push: (1 but Command['a']).what;
    }
    @seen
}
is-deeply used-by-a-statement(), ['two a 5', 'one a'], 'used by a statement of the body';

sub in-a-grammar() {
    grammar In::Grammar {
        my role Command[Str $name] { }
        my role Command[Str $name, Int $n] { method what() { "two $name $n" } }
        method made() { (1 but Command['a', 5]).what }
    }
    In::Grammar.made
}
is in-a-grammar(), 'two a 5', 'in a grammar';

sub traits() {
    class In::Trait {
        my role Command[Str $name] { method CALL-ME($self) { "one $name" } }
        my role Command[Str $name, &after] { method CALL-ME($self) { "two " ~ after($name) } }
        multi sub trait_mod:<is>(Method $m, Str :$command!) { $m does Command[$command] }
        multi sub trait_mod:<is>(Method $m, :$command! (Str $name, &after)) { $m does Command[$name, &after] }
        sub upper($s) { $s.uc }
        method first() is command('x') { * }
        method second() is command('y', &upper) { * }
    }
    (In::Trait.first, In::Trait.second)
}
is-deeply traits(), ('one x', 'two Y'), 'applied by a trait';

sub completes-a-stub() {
    class In::Stub {
        my role Command { ... }
        my role Command { method what() { 7 } }
        method made() { (1 but Command).what }
    }
    In::Stub.made
}
is completes-a-stub(), 7, 'the second completes a stub';
