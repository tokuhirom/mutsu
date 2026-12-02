# `$?ROLE` in a role's own body is the role

A role body's statements (not its methods) run when the role is composed. `$?ROLE` read there was `Nil`, so `role R { say $?ROLE.^name }` printed `Nil` where rakudo prints `R`.

`?ROLE` lives in the frame record (ADR-14843), and nothing filled it for those statements: a composed body ran in a record that carried only the composing class. That record now carries the role too (`begin_role_body_scope`), and a body run through `run_role_body_for_composition`, as a run-time mixin's is, gets a record with the role. `$?CLASS` in the body is still the class being composed (#19926).

Found while fixing this, and filed as #20001: role-body side effects can run out of source order, and a role that does another role runs its body twice.
