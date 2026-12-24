use crate::ast::Stmt;
use crate::runtime::source_code_text::CodeText;

/// The routines `[op]` and `[\op]` stand for. Each takes an operator and
/// answers the routine that reduces a list with it; with a true `$triangle`
/// that routine answers every partial result, as `[\op]` does.
///
/// An operator with more than two parameters takes that many elements for its
/// first step and one less for each step after it. The left reduction drops
/// elements that do not fill a step.
const REDUCERS_PRELUDE: &str = r#"
sub METAOP_REDUCE_LEFT(\op, $triangle = False) is implementation-detail {
    my $step = 2 < op.count < Inf ?? op.count !! 2;
    if $triangle {
        return sub (+values) {
            gather {
                my $args := ();
                my $first = True;
                for values -> \value {
                    $args := ($args.Slip, value);
                    if $first {
                        $first = False;
                        take value;
                    }
                    elsif $args.elems == $step {
                        my \result = op.(|$args);
                        $args := (result,);
                        take result;
                    }
                }
            }
        }
    }
    sub (+values) {
        my $args := ();
        my $folded = False;
        for values -> \value {
            $args := ($args.Slip, value);
            if $args.elems == $step {
                $args := (op.(|$args),);
                $folded = True;
            }
        }
        $folded ?? $args[0] !! op.(|$args)
    }
}
sub METAOP_REDUCE_RIGHT(\op, $triangle = False) is implementation-detail {
    my $more = 2 < op.count < Inf ?? op.count - 1 !! 1;
    if $triangle {
        return sub (+values) {
            gather {
                my $list := values.List;
                my $end = $list.elems;
                if $end < 2 {
                    take op.(|$list);
                }
                else {
                    my $result := $list[--$end];
                    take $result;
                    while $end {
                        my $from = max($end - $more, 0);
                        $result := op.(|$list[$from ..^ $end], $result);
                        take $result;
                        $end = $from;
                    }
                }
            }
        }
    }
    sub (+values) {
        my $list := values.List;
        my $end = $list.elems;
        return op.(|$list) if $end < 2;
        my $result := $list[--$end];
        while $end {
            my $from = max($end - $more, 0);
            $result := op.(|$list[$from ..^ $end], $result);
            $end = $from;
        }
        $result
    }
}
sub METAOP_REDUCE_CHAIN(\op, $triangle = False) is implementation-detail {
    if $triangle {
        return sub (+values) {
            gather {
                my $state = True;
                my $previous;
                my $first = True;
                for values -> \value {
                    if $first {
                        $first = False;
                        take True;
                    }
                    elsif $state {
                        my \result = op.($previous, value);
                        $state = False unless result;
                        take result;
                    }
                    else {
                        take False;
                    }
                    $previous := value;
                }
                take True if $first;
            }
        }
    }
    sub (+values) {
        my $previous;
        my $first = True;
        for values -> \value {
            return False unless $first or op.($previous, value);
            $first = False;
            $previous := value;
        }
        True
    }
}
sub METAOP_REDUCE_LIST(\op, $triangle = False) is implementation-detail {
    $triangle
        ?? sub (+values) {
               gather {
                   my $args := ();
                   for values -> \value {
                       $args := ($args.Slip, value);
                       take op.(|$args);
                   }
               }
           }
        !! sub (+values) { op.(|values) }
}
sub METAOP_REDUCE_LISTINFIX(\op, $triangle = False) is implementation-detail {
    $triangle
        ?? sub (\values) {
               gather {
                   my $args := ();
                   for values.list -> \value {
                       $args := ($args.Slip, value);
                       take op.(|$args);
                   }
               }
           }
        !! sub (|values) {
               my \list = values[0];
               values.elems == 1 ?? op.(|list.list) !! op.(|values)
           }
}
"#;

/// Prepend [`REDUCERS_PRELUDE`] to a unit that names one of its routines or
/// asks an operator for its `reducer`.
// Cost: O(n), n = source bytes (one substring search when absent).
pub(super) fn inject_reducers_prelude(source: &CodeText<'_>, stmts: &mut Vec<Stmt>) {
    if !(source.contains("METAOP_REDUCE_") || source.contains(".reducer")) {
        return;
    }
    use std::sync::OnceLock;
    static STMTS: OnceLock<Vec<Stmt>> = OnceLock::new();
    let prelude = STMTS.get_or_init(|| {
        crate::runtime::prelude_source::parse_prelude_source(REDUCERS_PRELUDE)
            .map(|(s, _)| s)
            .unwrap_or_default()
    });
    if prelude.is_empty() {
        return;
    }
    let mut combined = prelude.clone();
    combined.append(stmts);
    *stmts = combined;
}
