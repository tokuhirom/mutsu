# A routine with a `state` called from outside and from an attribute default
# (t/modules/module-state-sub-callers.t).
sub count() is export { state $n = 0; ++$n }
sub token($key) is export { state %tokens = (a => Any.new, b => Any.new); %tokens{$key} }
sub handler(Any:U $type) is export {
    state %handlers{Any:U} = Pair.new(Int, *.Int), Pair.new(Str, *.Str);
    %handlers{$type}
}
class Counted is export {
    has $.n = count();
    has $.token = token('a');
    has $.handler = handler(Int);
    method again() { count() }
}
