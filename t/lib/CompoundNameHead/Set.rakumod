# Uses the role under the short name `CompoundNameHead::Opts` publishes (#20505).
use CompoundNameHead::Opts;
unit module CompoundNameHead::Set;

class OptSet is export {
    has Opt @.options;
    method add(Opt $o) { @!options.push: $o; self }
}
