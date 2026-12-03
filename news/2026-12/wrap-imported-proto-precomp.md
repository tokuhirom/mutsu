# `.wrap` on an imported proto runs for named-only calls from a cached module

A routine imported from a module can be wrapped (`&llm-chat.wrap: -> |c { ... }`). The wrapper did not run for a call with only named arguments (`llm-chat(prompt => "x")`) once the module was loaded from the precompilation cache. The original candidate ran instead.

The cause was in the call path. A cached module's imported `proto` is a dispatcher `Sub` that carries its candidates. The call path resolved one of those candidates and called it before it looked for a wrap chain. A positional call that no candidate accepts fell through to the wrap-aware path, which is why only some calls were affected.

A wrapped dispatcher now runs its wrappers first, and the wrappee they reach dispatches the candidates. LLM::DWIM's `t/01-dwim.rakutest` passes 8/8 again (#20117).
