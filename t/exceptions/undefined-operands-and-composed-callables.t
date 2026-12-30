use Test;

# Operators and `sprintf` on type objects that have no number and no set, and
# the types a composed function does.

plan 41;

my class MyFailure is Failure { }
my class Plain { }
my enum Letter <a b>;
my enum Named (x => 'p', y => 'q');
my subset Whole of Int;

for '(<=)', '(>=)', '(<)', '(>)', '(==)', '(elem)', '(cont)' -> $op {
    dies-ok { EVAL "Mu $op (1,)" }, "Mu $op (1,) is refused";
    dies-ok { EVAL "(1,) $op Mu" }, "(1,) $op Mu is refused";
}
is (Any (<=) Mu.new.^name.Set).^name, 'Bool', 'Any is still an operand of a set relation';

dies-ok { MyFailure (<=) (1,) }, 'a subclass of Failure is no set';
dies-ok { MyFailure + 1 }, 'a subclass of Failure is no number';
dies-ok { MyFailure * 2 }, 'nor under *';
dies-ok { +MyFailure }, 'nor under prefix +';
dies-ok { Str =~= 1 }, 'Str =~= 1 is refused';

for Letter, Bool, Order, Whole, UInt -> $type {
    throws-like { quietly sprintf '%d', $type }, Exception,
        message => /'not applicable for value of type ' $($type.^name)/,
        "sprintf '%d' refuses {$type.^name}";
    throws-like { quietly $type.fmt('%d') }, Exception,
        message => /'Directive d not applicable for value of type ' $($type.^name)/,
        ".fmt('%d') refuses {$type.^name}";
}
is (quietly sprintf '%d', Named), '0', 'an enum of strings formats as 0';
is (quietly sprintf '%d', Plain), '0', 'and so does a class';
is sprintf('%d', b), '1', 'a value of an enum is a number';

my &composed = &abs ∘ &abs;
is &composed ~~ Routine, False, 'a composed function is no Routine';
is &composed ~~ Sub, False, 'and no Sub';
is &composed ~~ Block, True, 'but a Block';
is ({;} but role { }) ~~ Routine, False, 'a block with a role is no Routine';
is (sub { } but role { }) ~~ Routine, True, 'a sub with a role is one';
is (method { } but role { }) ~~ Method, True, 'a method with a role is a Method';
sub takes-routine(Routine $r) { 'taken' }
dies-ok { takes-routine(&composed) }, 'a Routine parameter refuses a composed function';
is takes-routine(&takes-routine), 'taken', 'and takes a sub';
