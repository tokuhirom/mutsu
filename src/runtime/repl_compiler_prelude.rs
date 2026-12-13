//! The Raku half of `nqp::getcomp("Raku")` (ADR-0122): the compiler object's
//! class and rakudo's core `REPL` class, registered on the first
//! `nqp::getcomp` call (`Interpreter::ensure_repl_compiler_prelude`).
//!
//! Both are ordinary Raku classes on purpose. Every method a caller can see is
//! a real method with a real signature, so `.^methods`, `.can` and overriding
//! work, and the only Rust behind them is the one primitive
//! `__mutsu_compiler_eval` (`runtime::repl_compiler`), which is where the
//! persistent-context work happens.
//!
//! `REPL` is adapted from rakudo's `src/core.c/REPL.rakumod` (Artistic-2.0),
//! keeping the surface ecosystem modules call — `new`, `init`, `repl-eval`,
//! `ctxsave`, `input-incomplete`, `input-toplevel-control`, `compiler` — and
//! leaving out the interactive loop and the line-editor mixins
//! (`Readline`/`Linenoise`/`Terminal::LineEditor`), which need a terminal and
//! are the job of mutsu's own CLI REPL (`src/repl.rs`).

/// Registered once per interpreter, in `GLOBAL`.
pub(super) const REPL_COMPILER_PRELUDE: &str = r#"
class GLOBAL::Perl6::Compiler {
    # HLL::Compiler's `parsegrammar`/`parseactions` accessors: with an argument
    # they replace the grammar/actions the compiler parses with, without one
    # they answer the current value. mutsu's own parser is not a replaceable
    # grammar object (a slang's rules reach the parser through `define_slang`,
    # ADR-0026); what `.eval` reads from a grammar set here is the list of
    # slangs the `$?LANG` it came from had active, which the unit is parsed
    # with (`parser::stmt::simple::slang_lang`).
    has Mu $!parsegrammar;
    has Mu $!parseactions;
    multi method parsegrammar() { $!parsegrammar }
    multi method parsegrammar(Mu $value) { $!parsegrammar = $value }
    multi method parseactions() { $!parseactions }
    multi method parseactions(Mu $value) { $!parseactions = $value }
    # `$code` is compiled as its own compilation unit. With `:outer_ctx` it
    # sees the lexicals, subs and operators a previous `.eval` left in that
    # context (one `$*CTXSAVE.ctxsave` handed back); without it, only the
    # setting. `:interactive` and every other adverb are accepted and ignored.
    method eval(Mu $code, Mu :$outer_ctx, *%adverbs) {
        my Mu $saver := $*CTXSAVE // Mu;
        __mutsu_compiler_eval(~$code, $outer_ctx, $saver, $!parsegrammar)
    }
    # HLL::Compiler's `lineof`: the 1-based line of offset `$pos` in
    # `$target`, every logical newline (`\n`, `\r\n`, `\r`, ...) counting
    # once. `:cache` keeps the line starts of the last target, so a slang
    # action asking for each statement's line scans the source once.
    # `:directives` (`#line` directives) is accepted and ignored.
    # Cost: O(log l) with a cache hit (plus an O(n) string compare),
    # O(n) otherwise; n = the length of $target, l = its line count.
    has Str $!lineof-target;
    has $!lineof-starts;
    method lineof(Mu $target, Int() $pos, :$cache, :$directives) {
        my Str $s = ~$target;
        unless $cache && $!lineof-target.defined && $!lineof-target eq $s {
            my @starts = 0;
            @starts.push: .to for $s.match(/\n/, :g);
            $!lineof-target = $s;
            $!lineof-starts = @starts.List;
        }
        my int $lo = 0;
        my int $hi = $!lineof-starts.elems;
        while $lo < $hi {
            my int $mid = ($lo + $hi) div 2;
            if $!lineof-starts[$mid] <= $pos { $lo = $mid + 1 } else { $hi = $mid }
        }
        $lo
    }
    method version_string(:$shorten-versions, :$no-unicode) {
        my $raku = $no-unicode ?? 'Raku(R)' !! "Raku\x[AE]";
        "Welcome to {$*RAKU.compiler.name} {$*RAKU.compiler.version}.\n"
          ~ "Implementing the $raku Programming Language {$*RAKU.version}."
    }
    method repl-mode() { $*IN.t ?? 'interactive' !! 'process' }
    method language_name() { 'Raku' }
    method language_version() { $*RAKU.version.Str.substr(1) }
    method implementation() { $*RAKU.compiler.name }
    method compiler_progname() { $*RAKU.compiler.name }
}
"#;

/// Rakudo's core `REPL` class, registered only when the program has not declared a
/// type of that name itself (the REPL distribution declares `role REPL`).
pub(super) const REPL_CLASS_PRELUDE: &str = r#"
class GLOBAL::REPL {
    has Mu $.compiler;
    has Bool $!multi-line-enabled;
    has $!save_ctx;

    # Unique internal values for out-of-band eval results
    has $!need-more-input = {};
    has $!control-not-allowed = {};

    method new(Mu \compiler, Mu \adverbs, $skip = %*ENV<RAKUDO_NO_VERSION>) {
        unless $skip {
            say compiler.version_string(
              :shorten-versions,
              :no-unicode($*DISTRO.is-win)
            );
            say '';
        }
        my $self = self.bless();
        $self.init(compiler, !%*ENV<RAKUDO_DISABLE_MULTILINE>);
        $self
    }

    method init(Mu \compiler, $multi-line-enabled --> Nil) {
        if compiler.repl-mode eq 'tty' && not $*IN.t {
            die "Invalid REPL environment: Unable to initialize REPL outside of a TTY";
        }
        $!compiler := compiler;
        $!multi-line-enabled = ?$multi-line-enabled;
    }

    method teardown() { }

    method repl-eval($code, \exception, *%adverbs) {
        CATCH {
            when X::Syntax::Missing {
                return $!need-more-input
                  if $!multi-line-enabled && .pos == $code.chars;
                .throw;
            }
            when X::Comp::FailGoal {
                return $!need-more-input
                  if $!multi-line-enabled && .pos == $code.chars;
                .throw;
            }
            when X::ControlFlow::Return {
                return $!control-not-allowed;
            }
            default {
                exception = $_;
                return;
            }
        }
        CONTROL {
            when CX::Emit | CX::Take { .rethrow; }
            when CX::Warn { .gist.say; .resume; }
            return $!control-not-allowed;
        }
        self.compiler.eval($code, |%adverbs)
    }

    method ctxsave(--> Nil) {
        $*MAIN_CTX := nqp::ctxcaller(nqp::ctx());
        $*CTXSAVE := 0;
    }

    method input-incomplete(Mu $value --> Bool:D) {
        $value === $!need-more-input
    }

    method input-toplevel-control(Mu $value --> Bool:D) {
        $value === $!control-not-allowed
    }
}
"#;
