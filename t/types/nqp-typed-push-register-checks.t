use Test;
use nqp;

plan 13;

my int @ints;
throws-like { nqp::push_s(@ints, 'x') }, Exception,
    message => /'MVMArray: push expected int register'/,
    'push_s cannot write a string register into an int array';

my str @strings;
throws-like { nqp::push_i(@strings, 7) }, Exception,
    message => /'MVMArray: push expected string register'/,
    'push_i cannot write an int register into a str array';

my num @nums;
throws-like { nqp::push_s(@nums, 'x') }, Exception,
    message => /'MVMArray: push expected num register'/,
    'push_s cannot write a string register into a num array';

sub push-sigilless(\v) { nqp::push_s(@strings, v) }
throws-like { push-sigilless(7) }, Exception,
    message => /'This type cannot unbox to a native string: P6opaque, Int'/,
    'a runtime Int cannot unbox to a native string';

my $list := nqp::list_s();
my $boxed = 7;
throws-like { nqp::push_s($list, $boxed) }, Exception,
    message => /'This type cannot unbox to a native string: P6opaque, Int'/,
    'a boxed Int cannot unbox to a native string';
is nqp::push_s($list, 42), '42', 'a numeric literal is unboxed at compile time';

throws-like { nqp::bindpos_s(@ints, 0, 'x') }, Exception,
    message => /'MVMArray: bindpos I64 expected int register'/,
    'bindpos_s cannot write a string register into an int array';
throws-like { nqp::bindpos_i(@strings, 0, 7) }, Exception,
    message => /'MVMArray: bindpos expected string register'/,
    'bindpos_i cannot write an int register into a str array';
my int8 @bytes;
throws-like { nqp::bindpos_s(@bytes, 0, 'x') }, Exception,
    message => /'MVMArray: bindpos I8 expected int register'/,
    'bindpos reports the native element width';
throws-like { nqp::bindpos_s(@strings, 0, $boxed) }, Exception,
    message => /'This type cannot unbox to a native string: P6opaque, Int'/,
    'bindpos_s refuses a runtime Int';
is nqp::bindpos_s(@strings, 0, 42), '42',
    'bindpos_s accepts a statically unboxed numeric literal';

my $allomorph = <1>[0];
is nqp::push_s($list, $allomorph), '1',
    'an IntStr allomorph unboxes its Str facet';

my $native := nqp::list_i();
nqp::push_i($native, 31);
is nqp::push_s($list, nqp::shift_i($native)), '31',
    'a native int op result is coerced at the string op call site';
