use Test;

plan 5;

# `.throw` gives every exception the frames of its throw site, whatever its
# class is called. mutsu recognized an exception by its spelling
# (`Exception`, `X::*`, `CX::*`), so a user `class E is Exception`, or an
# `X::` class declared inside a package (its name is `Pkg::X::...`), was
# thrown with no backtrace: Rakuish's error location read `.backtrace` and
# found nothing (#19244, t/82-errors-recall.t). Each expected value is
# rakudo 2026.11's.

sub frames($ex) {
    $ex.backtrace.list.map({ "{.subname}:{.line}" }).join(' ')
}

class E is Exception { has $.message }
sub thrower { E.new(message => 'x').throw }
try {
    thrower;
    CATCH { default {
        like frames($_), /^ 'throw:65 thrower:18 ' /, 'a user exception class';
        ok .backtrace.list[1].file.ends-with('user-exception-throw-backtrace.t'),
            'its frame names this file';
    } }
}

module Pkg {
    our class X::Denied is Exception { has $.message }
    our sub deny { X::Denied.new(message => 'no').throw }
}
try {
    Pkg::deny;
    CATCH { default {
        is .^name, 'Pkg::X::Denied', 'an X:: class declared in a package';
        like frames($_), /^ 'throw:65 deny:30 ' /, 'carries its throw site';
    } }
}

class F is Exception { has $.message; has $.line }
try {
    F.new(message => 'z').throw;
    CATCH { default { nok .line.defined, 'an attribute of the class is left alone' } }
}
