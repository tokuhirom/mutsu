# Imported types, own `+=`, Proxies and raw parameters: causes of failing distributions

A sweep of the distributions found regressions since v2.0.0. Their causes:

- A type imported from a package of a module, used as a return or parameter
  type of a class, was compared with a package's type of the same name and
  refused: "expected Renderer but got Renderer" (Template::Jinja2, LLM::Chat,
  BDD::Behave, Syndicate, static, LibTmux), or named `CORE::X::Y`
  (Net::Postgres, Protocol::Postgres).
- `$x += 1` above a user's own `multi infix:<+=>` was compiled into itself
  without end and crashed (CRDT).
- A `Proxy` passed as a named argument to `.new` through `nextsame`, or to
  `.bless`, reached a typed attribute without a FETCH and failed its type check
  (TCP::LowLevel, Net::BGP).
- A closure forgot that a raw parameter it captured names a value with no
  Scalar once the call had returned, or on another thread. `$x.VAR` answered
  `Scalar` and `nqp::eqaddr` did not recognize the object, so `last` did not end
  a parallel `.map` (ParaSeq).
- `$h{@keys}:delete` removed nothing when `$h` held an object hash
  (App::RaCoCo).
