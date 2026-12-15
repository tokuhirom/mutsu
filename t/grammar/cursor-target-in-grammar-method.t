use Test;

plan 2;

# A grammar method called from a rule sees the cursor's `.target`, the
# subject text, next to `.orig` and `.pos` (GraphQL's parse error helper).
grammar G {
    token TOP { 'a' <b> }
    token b { 'b' || <.error('want b')> }
    method error($msg) {
        die "$msg at {self.pos}: {self.target.substr(0, self.pos)}|{self.orig}"
    }
}

throws-like { G.parse('ax') }, Exception, message => 'want b at 1: a|ax',
    'self.target in a grammar method';
ok G.parse('ab'), 'the grammar still parses its input';
