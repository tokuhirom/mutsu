use Test;

# A routine of a package that uses the package's variable, and has a nested
# block that declares a variable of the same name, called through its value.
# The block's variable is the block's only (#23556).

plan 14;

module Scalars {
    my $kept;
    our sub fill() { $kept //= do { my $kept; $kept = 5; $kept } }
    our sub kept() { $kept }

    my $after = 7;
    our sub read-after() { { my $after = 5; $after++ }; $after }
    our sub write-after($v) { { my $after = 5; $after++ }; $after = $v }
    our sub after() { $after }

    my $count = 0;
    our sub bump() { { my $count = 5; $count++ }; $count++ }
    our sub count() { $count }

    my $hidden;
    my sub hidden-write($v) { { my $hidden = 5; $hidden++ }; $hidden = $v }
    our sub through-value($v) { my &w = &hidden-write; w($v) }
    our sub hidden() { $hidden }
}

(&Scalars::fill)();
is Scalars::kept(), 5, '//= with a block that declares the name';
is (&Scalars::read-after)(), 7, 'a read after the block';
(&Scalars::write-after)(3);
is Scalars::after(), 3, 'a write after the block';
(8, 9).map(&Scalars::write-after).eager;
is Scalars::after(), 9, 'a write from .map(&routine)';
(&Scalars::bump)() for ^2;
is Scalars::count(), 2, 'an increment after the block';
Scalars::through-value(4);
is Scalars::hidden(), 4, 'a `my sub` called through a variable';

module Containers {
    my @pushed;
    our sub push-it($v) { { my @pushed = 5; @pushed.push(6) }; @pushed.push($v) }
    our sub pushed() { @pushed }

    my @assigned;
    our sub assign-it() { { my @assigned = 5; @assigned.push(6) }; @assigned = 3, 4 }
    our sub assigned() { @assigned }

    my @element;
    our sub element-it() { { my @element = 5; @element.push(6) }; @element[1] = 3 }
    our sub element() { @element }

    my %hash;
    our sub hash-it() { { my %hash = a => 5; %hash<c> = 6 }; %hash<b> = 3 }
    our sub hash() { %hash }
}

(&Containers::push-it)($_) for 1, 2;
is-deeply Containers::pushed(), [1, 2], '.push after the block';
(&Containers::assign-it)();
is-deeply Containers::assigned(), [3, 4], 'an array assignment after the block';
(&Containers::element-it)();
is Containers::element().elems, 2, 'an element store after the block';
is Containers::element()[1], 3, '... stores into the package array';
(&Containers::hash-it)();
is-deeply Containers::hash(), {b => 3}, 'a hash element store after the block';

# The same forms called by name.
Scalars::write-after(12);
is Scalars::after(), 12, 'a write from a call by name';
Containers::push-it(3);
is-deeply Containers::pushed(), [1, 2, 3], '.push from a call by name';

my $file = 1;
sub file-write() { { my $file = 5; $file++ }; $file = 3 }
(&file-write)();
is $file, 3, 'a file-scope variable';
