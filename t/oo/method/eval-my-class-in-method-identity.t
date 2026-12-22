use Test;

# A `my class` declared by the same `EVAL` string from a method names itself
# inside its own body (an attribute trait, BEGIN) as the class being declared,
# on every run, not the class an earlier run declared (#23047).

plan 3;

class L {
    method d {
        EVAL q:to/END/;
            my class FD {
                has $.x is rw is default(FD);
                has $.y = BEGIN { FD.^name };
            }
            my $o = FD.new;
            $o.x = Nil;
            ($o.x === FD, $o.x.WHICH eq FD.WHICH)
            END
    }
}

my @runs = (L.d for ^4);
ok @runs.map(*[0]).all, 'is default(FD) is the class being declared on every run';
ok @runs.map(*[1]).all, 'the trait argument is that run\'s own class';

class M {
    method w {
        EVAL 'my class G { has $.t = do { G.WHICH } }; G.new.t eq G.WHICH'
    }
}
ok (M.w for ^4).all, 'an attribute default reading its class sees that run\'s class';
