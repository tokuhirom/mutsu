use v6;
use Test;

# A bare `proceed` / `succeed` takes a statement modifier like any other
# statement (#20634; Spit's `proceed unless .stage2-done;`).

plan 6;

my @seen;
given 1 {
    when Int { push @seen, 'int'; proceed unless False; push @seen, 'not reached' }
    default  { push @seen, 'default' }
}
is @seen.join(','), 'int,default', 'proceed unless TRUE-CONDITION proceeds';

@seen = ();
given 1 {
    when Int { proceed if False; push @seen, 'stayed' }
    default  { push @seen, 'default' }
}
is @seen.join(','), 'stayed', 'proceed if FALSE does not proceed';

@seen = ();
given 1 {
    when Int { succeed if True; push @seen, 'not reached' }
}
is @seen.elems, 0, 'succeed if TRUE leaves the when block';

@seen = ();
given 1 {
    when Int { succeed if False; push @seen, 'stayed' }
}
is @seen.join(','), 'stayed', 'succeed if FALSE does not leave';

class A { method stage2-done { False } }
@seen = ();
given A.new {
    when *.isa('A') {
        proceed unless .stage2-done;
        push @seen, 'not reached';
    }
    default { push @seen, 'default' }
}
is @seen.join(','), 'default', 'the modifier condition is a topic method call';

@seen = ();
given 1 { when Int { proceed; }; default { push @seen, 'default' } }
is @seen.join(','), 'default', 'a bare proceed still proceeds';
