use Test;

plan 12;

# A BEGIN nested in a scope that declares an operator code variable
# (`my &infix:<op>`) reaches it at parse time, as it reaches a plain `my &f`:
# unassigned it holds `Callable`, and what a BEGIN assigns is what the next
# BEGIN of the scope calls, through the operator form too (#20166). None of
# the enclosing routines is called before the BEGINs have run.

my ($unset, $call, $reduce, $zip, $rev, $prefix, $postfix, $what);
sub unset { my &infix:<a1> = { $^a ~ $^b }; BEGIN $unset = &infix:<a1>.defined; 1 a1 2 }
is $unset, False, 'an operator variable is unassigned at BEGIN time';
is unset(), '12', '... and its initializer still runs when the scope does';

sub assigned {
    my &infix:<a2>;
    BEGIN &infix:<a2> = { $^a ~ '|' ~ $^b };
    BEGIN $call = 1 a2 2;
    BEGIN $reduce = [a2] 1, 2, 3;
    BEGIN $zip = ((1, 2) Za2 (3, 4));
    BEGIN $rev = 1 Ra2 2;
    BEGIN $what = &infix:<a2>.^name;
}
is $call, '1|2', 'a BEGIN calls the operator a BEGIN before it assigned';
is $reduce, '1|2|3', '... in a reduction';
is-deeply $zip, ('1|3', '2|4'), '... under Z';
is $rev, '2|1', '... under R';
is $what, 'Block', '... and reads the variable';

sub prefixed { my &prefix:<a3>; BEGIN &prefix:<a3> = { "<$^a>" }; BEGIN $prefix = a3 7 }
is $prefix, '<7>', 'a prefix operator variable';

sub postfixed { my &postfix:<!!>; BEGIN &postfix:<!!> = { $^a * 2 }; BEGIN $postfix = 4!! }
is $postfix, 8, 'a postfix operator variable';

# A routine operator of the unit or of a scope, reached through a reduction
# or a meta-operator: the BEGIN sees the routine, not an unknown name.
sub infix:<a4>($a, $b) { "$a-$b" }
my ($unit-reduce, $scope-reduce, $scope-rev);
BEGIN $unit-reduce = [a4] 1, 2, 3;
is $unit-reduce, '1-2-3', "a reduction over the unit's operator routine";
sub scoped { sub infix:<a5>($a, $b) { "$a+$b" }; BEGIN $scope-reduce = [a5] 1, 2; BEGIN $scope-rev = 1 Ra5 2 }
is $scope-reduce, '1+2', "a reduction over a scope's operator routine";
is $scope-rev, '2+1', '... and R over it';
