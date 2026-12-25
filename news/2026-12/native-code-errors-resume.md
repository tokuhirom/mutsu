# An error in a hot routine can be resumed, and keeps its backtrace

Once a routine ran as native code, `.resume` after an error that a built-in method or an operator raised
left the routine instead of continuing it, and the routine was missing from the backtrace. Both now
work as they do before the routine gets hot.
