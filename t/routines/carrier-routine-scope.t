use Test;

# The carrier compiles only ad-hoc fragments. Their return target follows the
# running frame, while an owned closure keeps its definition-site target.
plan 9;

my $outside = rx/{ return 4 }/;
throws-like { 'a' ~~ $outside }, X::ControlFlow::Return,
    'a regex code block outside a routine cannot return from its caller';

sub call-outside($regex) { 'a' ~~ $regex; 9 }
throws-like { call-outside($outside) }, X::ControlFlow::Return,
    'a stored regex keeps its mainline return target across a routine call';

sub named-carrier() {
    my $regex = rx/{ return 4 }/;
    'a' ~~ $regex;
    9;
}
is named-carrier(), 4, 'regex code returns from a named routine';

my &anonymous = sub () {
    my $regex = rx/{ return 5 }/;
    'a' ~~ $regex;
    9;
};
is anonymous(), 5, 'regex code returns from an anonymous routine';

sub interpolation-carrier() {
    my $regex = rx/<{ return 7 }>/;
    'a' ~~ $regex;
    9;
}
is interpolation-carrier(), 7, 'regex interpolation returns from its routine';

sub assertion-carrier() {
    my $regex = rx/<?{ return 8 }>/;
    'a' ~~ $regex;
    9;
}
is assertion-carrier(), 8, 'regex assertion returns from its routine';

sub quantifier-carrier() {
    my $regex = rx/a ** { return 4 }/;
    'a' ~~ $regex;
    9;
}
is quantifier-carrier(), 4, 'regex quantifier code returns from its routine';

sub named-regex-code() {
    my regex inner { { return 4 } }
    'a' ~~ /<inner>/;
    9;
}
throws-like { named-regex-code() }, X::ControlFlow::Return,
    'a named regex code block does not borrow its caller routine target';

my &owned = -> { return 6 };
sub call-owned(&f) { f(); 9 }
throws-like { call-owned(&owned) }, X::ControlFlow::Return,
    'an owned closure keeps its definition-site return target';
