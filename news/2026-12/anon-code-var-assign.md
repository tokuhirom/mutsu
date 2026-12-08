# `& = { ... }` assigns to an anonymous code variable

A bare `&` as an assignment target (`& = { .defined && .key eqv $key }`) was
read as the fixed name `&__ANON_CODE__`, which nothing declared, so the
statement died with "Cannot modify an immutable value". It is now an
anonymous state variable like a bare `$`, and the statement's value is the
assigned code. ArrayHash builds its key matchers this way (`sub want($key)`);
found by the REA-only ecosystem sweep (ADR-20342).
