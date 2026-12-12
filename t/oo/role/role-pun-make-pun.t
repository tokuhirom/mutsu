use Test;

# Punning a role goes through its HOW's `make_pun`, so a user mixin on the
# role HOW can replace the pun (#21186; Punnable's `t/01-punnable.t`).

plan 9;

role R2 { method r {...} }
R2.HOW does role {
    method make_pun($obj) {
        my $pun := Metamodel::ClassHOW.new_type(:name(self.name($obj)));
        for $obj.^methods.grep({.?yada}).map: {.name} -> $stub {
            $pun.^add_method($stub, method () {...})
        }
        $pun.^add_role: $obj;
        $pun.^compose;
        $pun
    }
}

my $o = R2.new;
ok $o ~~ R2, 'R.new builds the pun a user make_pun returns';
is $o.^name, 'R2', 'the pun carries the name make_pun gave it';
ok R2.^pun =:= R2.^pun, '.^pun answers one cached pun';
ok $o.WHAT =:= R2.^pun, 'an instance is of the pun .^pun answers';
dies-ok { $o.r }, 'the stub make_pun added still dies when called';

my $calls = 0;
role Counted { method hi { 'hi' } }
Counted.HOW does role {
    method make_pun($obj) {
        $calls++;
        my $pun := Metamodel::ClassHOW.new_type(:name('CountedPun'));
        $pun.^add_role: $obj;
        $pun.^compose;
        $pun
    }
}
is Counted.new.hi, 'hi', 'a method of the role runs on the custom pun';
is Counted.new.^name, 'CountedPun', 'R.new is an instance of the custom pun';
is $calls, 1, 'make_pun runs once per role';

role Plain { method m { 42 } }
is Plain.new.m, 42, 'a role without a make_pun override still puns natively';
