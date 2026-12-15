# `constant X = /.../` compiles again

A term constant whose initializer is a bare `/.../` regex (`my constant RX =
/ ^ \w+ $ /`) failed to compile with "literal Regex without a declarator
tree". The parse computes the constant, and the RakuAST frontend recognises
the regex it left by its pattern handle; stripping the source spellings gave
the value a new handle, so the frontend no longer knew it. The handle is now
kept. App::Moneymoor, App::Ariza and Red load again.
