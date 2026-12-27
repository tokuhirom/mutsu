use Test;

# Methods of exceptions (#25042). Every
# expectation is what Rakudo answers.

subtest 'exceptions' => {
    class E is Exception { method message { '5' } }
    throws-like { E.new.Numeric }, X::Multi::NoMatch, 'an Exception has no number';
    throws-like { +E.new }, X::Multi::NoMatch, 'not under prefix + either';
    try die '5';
    is +$!, 5, 'an X::AdHoc is the number of its payload';
    is E.new.vault-backtrace, Nil, '.vault-backtrace';
    is E.new.is-compile-time, False, '.is-compile-time';
    is X::AdHoc.new.is-compile-time, False, '... of an X::AdHoc';
}

done-testing;
