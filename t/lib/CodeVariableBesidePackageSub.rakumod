unit module CodeVariableBesidePackageSub;

my &f = sub { 64 };
package In {
    sub f { 65 }
    our sub by-name { ::('&f')() }
}
sub inner-sub-by-name is export { In::by-name() }
sub outer-variable-by-name is export { ::('&f')() }
