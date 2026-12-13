use Test;

# A CATCH handler runs at the throw site, on top of the frames the
# exception came out of. Inside a `my sub` declared in a method, `self`
# in the handler is still that method's invocant: it used to answer the
# invocant of the method that threw (BDD::Behave's runner called
# `self.full-description` there and got "No such method"). Checked
# against rakudo.

plan 4;

class Thrower { method execute { die 'boom' } }
class Runner {
    method describe { 'runner' }
    method in-sub($t) {
        my $seen;
        my sub body() {
            $t.execute;
            CATCH { default { $seen = self.describe } }
        }
        body();
        $seen
    }
    method in-try($t) {
        my $seen;
        my sub body() {
            try {
                $t.execute;
                CATCH { default { $seen = self.^name } }
            }
        }
        body();
        $seen
    }
    method class-in-sub($t) {
        my $seen;
        my sub body() { $t.execute; CATCH { default { $seen = $?CLASS.^name } } }
        body();
        $seen
    }
}

my $r = Runner.new;
is $r.in-sub(Thrower.new), 'runner', 'self in a CATCH of a my sub is the enclosing method invocant';
is $r.in-try(Thrower.new), 'Runner', '...in a try block with a CATCH too';
is $r.class-in-sub(Thrower.new), 'Runner', '$?CLASS in that CATCH is the declaring class';
lives-ok { $r.in-sub(Thrower.new) }, 'the handler does not die calling a method of the right invocant';
