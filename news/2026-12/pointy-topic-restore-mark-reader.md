# The pointy-topic restore mark has one producer and one reader

ADR-21128 slice 11. A `given`/`with` pointy parameter's binding marks its declaration so the
compiler restores the outer `$_` after it. The producer and the compiler's two readers each
matched their own list of statement sequences to find the mark. Both now go through
`ast::var_marks::{with_restore_pointy_given_topic, restores_pointy_given_topic}`, over every
statement sequence. The `synthetic-block-consumers` ratchet drops from 24 to 20.
