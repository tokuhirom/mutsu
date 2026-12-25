use super::*;
use crate::rakuast::pod_unit::UnitBlock;
use std::borrow::Cow;

/// Where in a source the Pod blocks live, as byte ranges, recorded with a
/// precompiled module so a hit rebuilds `$=pod` from those ranges alone
/// instead of scanning every line (ADR-12026 §2.4).
pub(crate) type PodRanges = Vec<(usize, usize)>;

impl Interpreter {
    /// Build `$=pod` from `input`'s Pod blocks.
    // Cost: O(n), n = size of the source.
    pub(super) fn collect_pod_blocks(&mut self, input: &str) {
        let blocks = read_blocks(input).0;
        self.declarator_docs.pod_block_starts = blocks.iter().map(|block| block.from).collect();
        let entries = self.podify_all(&blocks);
        // Last: a configuration value is evaluated as a unit of its own, which
        // sets the field too.
        let data_blocks = blocks
            .iter()
            .filter_map(|block| super::io_pod::data_block(self, &block.node))
            .collect();
        self.declarator_docs.data_blocks = data_blocks;
        self.env
            .insert("=pod".to_string(), Value::real_array(entries));
    }

    /// The Pod entries of a whole source.
    // Cost: O(n), n = size of the source.
    pub(crate) fn scan_pod_source(&mut self, input: &str) -> Vec<Value> {
        let blocks = read_blocks(input).0;
        self.podify_all(&blocks)
    }

    // Cost: O(n), n = size of the blocks.
    fn podify_all(&mut self, blocks: &[UnitBlock]) -> Vec<Value> {
        blocks
            .iter()
            .map(|block| super::io_pod::podify(self, &block.node))
            .collect()
    }

    /// Build `$=pod` from just the Pod `ranges` of a source (see
    /// [`pod_ranges_of`]); the rest of the source holds no Pod.
    // Cost: O(r), r = total size of the ranges.
    pub(super) fn collect_pod_blocks_in_ranges(&mut self, input: &str, ranges: &PodRanges) {
        let mut text = String::new();
        for &(start, end) in ranges {
            match input.get(start..end) {
                Some(piece) => text.push_str(piece),
                // A stale range: scan the whole source instead.
                None => return self.collect_pod_blocks(input),
            }
            // A blank line keeps two separate ranges from reading as one block.
            text.push_str("\n\n");
        }
        self.collect_pod_blocks(&text);
        // The pieces are not at their source offsets, so the blocks carry none.
        self.declarator_docs.pod_block_starts = Vec::new();
    }
}

/// The byte ranges of `input` that hold its Pod blocks, or none when they
/// cannot be isolated (a heredoc body inside one).
// Cost: O(n), n = size of the source.
pub(crate) fn pod_ranges_of(input: &str) -> Option<PodRanges> {
    let (blocks, masked) = read_blocks(input);
    let mut ranges: PodRanges = Vec::new();
    for block in blocks {
        if masked[block.from..block.to] != input[block.from..block.to] {
            return None;
        }
        match ranges.last_mut() {
            Some(last) if last.1 >= block.from => last.1 = last.1.max(block.to),
            _ => ranges.push((block.from, block.to)),
        }
    }
    Some(ranges)
}

/// The Pod blocks of a whole source, and the source they were read from: its
/// heredoc bodies are blanked out.
// Cost: O(n), n = size of the source.
fn read_blocks(input: &str) -> (Vec<UnitBlock>, Cow<'_, str>) {
    // Every Pod directive starts with `=`: a source without one has no
    // blocks, which spares each string `EVAL` the line scan (#22586).
    if !input.contains('=') {
        return (Vec::new(), Cow::Borrowed(input));
    }
    let masked = without_heredoc_bodies(input);
    (crate::rakuast::pod_unit::read(&masked), masked)
}

/// `input` with the text of every heredoc body blanked out, each byte at its
/// own offset: a directive in one is the heredoc's text.
// Cost: O(n), n = size of the source.
fn without_heredoc_bodies(input: &str) -> Cow<'_, str> {
    let lines: Vec<&str> = input.lines().collect();
    let inside = Interpreter::heredoc_body_lines(&lines);
    if !inside.contains(&true) {
        return Cow::Borrowed(input);
    }
    let mut out = String::with_capacity(input.len());
    for (line, masked) in input.split_inclusive('\n').zip(inside) {
        if masked {
            let end = line.trim_end_matches(['\n', '\r']).len();
            out.push_str(&" ".repeat(end));
            out.push_str(&line[end..]);
        } else {
            out.push_str(line);
        }
    }
    Cow::Owned(out)
}
