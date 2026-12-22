use Test;

# Storing a Seq into an `@`/`%` container iterates it, which consumes it
# (#23081), unless it was cached or read before.

sub fresh() { (1..4).map(* + 0) }
sub consumed(\s) {
    s.elems;
    False;
    CATCH { when X::Seq::Consumed { return True } }
}

subtest 'array stores' => {
    plan 14;
    { my \s = fresh; my @a = s; is-deeply @a, [1, 2, 3, 4], 'declaration stores the elements'; ok consumed(s), '... and consumes'; }
    { my \s = fresh; my @a; @a = s; ok consumed(s), 'assignment'; }
    { my \s = fresh; my @a; my $r = (@a = s); is-deeply @a, [1, 2, 3, 4], 'assignment as an expression'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my Int @a = s; ok consumed(s), 'typed array'; }
    { my \s = fresh; my int @a = s; is @a.join(','), '1,2,3,4', 'native array'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my @a[4] = s; ok consumed(s), 'shaped array'; }
    { my \s = fresh; our @o = s; ok consumed(s), 'our declaration'; }
    { my \s = fresh; my @a; { @a = s }; ok consumed(s), 'inside a block'; }
    { my \s = fresh; my @a; my sub f { @a = s }; f; ok consumed(s), 'inside a closure'; }
    { my \s = fresh; my @a = True ?? s !! 1; ok consumed(s), 'through a ternary'; }
    { my \s = fresh; state @kept = s; ok consumed(s), 'state declaration'; }
}

subtest 'every kind of source' => {
    plan 8;
    { my \s = (1, 2, 3).Seq; my @a = s; ok consumed(s), 'List.Seq'; }
    { my \s = gather { take 1; take 2 }; my @a = s; is @a.elems, 2, 'gather'; ok consumed(s), '... consumed'; }
    { my \s = 'a b'.words; my @a = s; ok consumed(s), 'words'; }
    { my \s = (1, 2, 3 ... 9); my @a = s; ok consumed(s), 'sequence operator'; }
    { my \s = [1, 2, 3, 4].grep(* > 2); my @a = s; is-deeply @a, [3, 4], 'grep of an array'; ok consumed(s), '... consumed'; }
    { my \s = { a => 1 }.pairs; my %h = s; ok consumed(s), 'Hash.pairs'; }
}

subtest 'hash stores iterate an itemized Seq too' => {
    plan 8;
    { my \s = fresh; my %h = s; is-deeply %h, %(1 => 2, 3 => 4), 'declaration'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my %h; %h = s; ok consumed(s), 'assignment'; }
    { my \s = fresh; my %h{Int} = s; ok consumed(s), 'object hash'; }
    { my $s = fresh; my %h = $s; is-deeply %h, %(1 => 2, 3 => 4), 'declaration from a scalar'; ok consumed($s), '... consumes'; }
    { my $s = fresh; my %h; %h = $s; ok consumed($s), 'assignment from a scalar'; }
    { my $s = fresh; my %h is Map = $s; ok consumed($s), 'a Map declaration'; }
}

subtest 'list and slice assignment' => {
    plan 11;
    { my \s = fresh; my ($a, $b) = s; is-deeply ($a, $b), (1, 2), 'declaration list'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my ($a, @b) = s; is-deeply @b, [2, 3, 4], 'with an array target'; ok consumed(s), '... consumes'; }
    { my $s = fresh; my ($a, $b) = $s; ok consumed($s), 'declaration list from a scalar'; }
    { my \s = fresh; my ($a, $b); ($a, $b) = s; is-deeply ($a, $b), (1, 2), 'assignment list'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my @a = 0, 0, 0, 0; @a[0, 1, 2, 3] = s; is-deeply @a, [1, 2, 3, 4], 'array slice'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my %h; %h<a b> = s; is-deeply %h, %(:1a, :2b), 'hash slice'; ok consumed(s), '... consumes'; }
}

subtest 'array composers, constructors and append' => {
    plan 8;
    { my \s = fresh; my $a = [s]; is-deeply $a, $[1, 2, 3, 4], '[s]'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my $a = Array.new(s); is $a.elems, 4, 'Array.new'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my @a; @a.append(s); is-deeply @a, [1, 2, 3, 4], 'append'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my @a = 0,; @a.prepend(s); is-deeply @a, [1, 2, 3, 4, 0], 'prepend'; ok consumed(s), '... consumes'; }
}

subtest 'attributes' => {
    plan 8;
    my class A {
        has @.a is rw;
        has %.h;
        method set(\x) { @!a = x }
    }
    { my \s = fresh; is-deeply A.new(a => s).a, [1, 2, 3, 4], '.new for an array attribute'; ok consumed(s), '... consumes'; }
    { my \s = fresh; is A.new(h => s).h.elems, 2, '.new for a hash attribute'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my $o = A.new; $o.set(s); is-deeply $o.a, [1, 2, 3, 4], 'assignment in a method'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my $o = A.new; $o.a = s; is-deeply $o.a, [1, 2, 3, 4], 'assignment through the accessor'; ok consumed(s), '... consumes'; }
}

subtest 'what keeps the Seq readable' => {
    plan 9;
    { my \s = fresh; my @a = s, 5; is @a.elems, 2, 'one of several elements'; nok consumed(s), '... is stored'; }
    { my \s = fresh; my @a; @a.push(s); nok consumed(s), 'push'; }
    { my \s = fresh; my $a = [s, 5]; nok consumed(s), '[s, 5]'; }
    { my $s = fresh; my @a = $s; is @a.elems, 1, 'an itemized Seq is one element'; nok consumed($s), '... and stays readable'; }
    { my \s = fresh; my @a = s.cache; nok consumed(s), '.cache'; }
    { my \s = fresh; s.cache; my @a = s; nok consumed(s), 'a Seq cached before'; }
    { my \s = fresh; s.elems; my @a = s; my @b = s; is-deeply @b, [1, 2, 3, 4], 'a Seq counted before can be stored twice'; }
}

{
    my \s = fresh;
    my @a = s;
    throws-like { my @b = s }, X::Seq::Consumed, 'a second store of the same Seq dies';
}


subtest 'accessors, `our` and Hash.push' => {
    plan 10;
    my class A { has @.a is rw; has %.h is rw }
    { my \s = fresh; my $o = A.new; $o.a = s; is-deeply $o.a, [1, 2, 3, 4], 'array accessor'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my $o = A.new; $o.h = s; is $o.h.elems, 2, 'hash accessor'; ok consumed(s), '... consumes'; }
    { my \s = fresh; my %h; %h.push(s); is %h.elems, 2, 'Hash.push'; ok consumed(s), '... consumes'; }
    { our @p = (1..4).map(* + 0); is-deeply @p, [1, 2, 3, 4], 'an our array keeps the elements of a map'; }
    { my \s = fresh; our %q = s; is %q.elems, 2, 'an our hash keeps its pairs'; ok consumed(s), '... and consumes'; }
    { my \s = fresh; our @r = s; is-deeply @r, [1, 2, 3, 4], 'an our array from a named Seq'; }
}

subtest 'append stores an itemized Seq unread' => {
    plan 6;
    { my $s = fresh; my @a; @a.append($s); is @a.elems, 1, 'append($s) adds one element'; nok consumed($s), '... and reads nothing'; }
    { my $s = gather { take 1; take 2 }; my @a; @a.prepend($s); is @a.elems, 1, 'a gather too'; nok consumed($s), '... unread'; }
    { my \s = gather { take 1; take 2 }; my @a; @a.append(s, 3); is @a.elems, 2, 'each of several arguments is one element'; nok consumed(s), '... unread'; }
}

done-testing;
