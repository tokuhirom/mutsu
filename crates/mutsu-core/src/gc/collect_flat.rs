//! Trial deletion over a flat index (ADR-22946 D4).
//!
//! The seed walk visits each node of the candidate subgraph once and writes
//! it into a table: one owning handle, its scratch count, its color, and its
//! children as indices. Mark gray, scan, scan black and collect white then
//! run over indices, with no handle clone or drop per edge and no child
//! `Vec` per node. Before the table exists, a node's header `strong` field
//! holds its table index (the header color `White` marks "already indexed");
//! afterwards the header gets the scratch count back, so `MUTSU_GC_VERIFY`
//! and the finalizer bookkeeping read the counts they always did.

use super::gc_ptr::{Color, ErasedGc};

const BLACK: u8 = 0;
const GRAY: u8 = 1;
const WHITE: u8 = 2;

/// The candidate subgraph of one collect.
pub(super) struct FlatGraph {
    /// One owning handle per node; roots first.
    nodes: Vec<ErasedGc>,
    /// Number of distinct roots (indices `0..roots`).
    roots: usize,
    /// Scratch count: program handles net of the table's own.
    count: Vec<i64>,
    color: Vec<u8>,
    /// Children of node `i` are `edges[starts[i]..starts[i + 1]]`.
    starts: Vec<u32>,
    edges: Vec<u32>,
}

/// What trial deletion found.
pub(super) struct FlatOutcome {
    /// Handles to the garbage nodes.
    pub white: Vec<ErasedGc>,
    /// Handles to the roots that survived.
    pub surviving_roots: Vec<ErasedGc>,
    pub traced: usize,
    pub revived: usize,
    pub cycles: usize,
}

impl FlatGraph {
    /// Index every node reachable from `roots` and seed its scratch count.
    /// Runs with the world stopped, so the counts cannot move under it.
    // Cost: O(n + e) over the subgraph reachable from `roots`, one trace per node.
    pub(super) fn build(roots: Vec<ErasedGc>) -> FlatGraph {
        let mut nodes: Vec<ErasedGc> = Vec::with_capacity(roots.len() * 2);
        for root in roots {
            // A root reached twice keeps its first index.
            if root.gc_color() == Color::White {
                continue;
            }
            root.gc_set_color(Color::White);
            root.gc_set_strong(nodes.len());
            nodes.push(root);
        }
        let root_count = nodes.len();
        let mut starts: Vec<u32> = Vec::with_capacity(nodes.len() + 1);
        let mut edges: Vec<u32> = Vec::with_capacity(nodes.len() * 2);
        starts.push(0);
        // Recording: a node whose trace stops at a shared wrapper is parked
        // until the wrapper is its own again (`parked`, #19779).
        let mut recorder = super::parked::Recorder::begin();
        let mut i = 0;
        while i < nodes.len() {
            let node = nodes[i].clone();
            recorder.trace(&node, &mut |child| {
                if child.gc_color() != Color::White {
                    child.gc_set_color(Color::White);
                    child.gc_set_strong(nodes.len());
                    nodes.push(child.clone());
                }
                edges.push(child.gc_strong() as u32);
            });
            drop(node);
            starts.push(edges.len() as u32);
            i += 1;
        }
        drop(recorder);
        // The table holds exactly one handle per node. The headers keep their
        // index and `White` mark until `trial_delete` writes the final counts
        // back; only the verify snapshot reads a header count before that.
        let seed_headers = super::collect::verify_enabled();
        let mut count = Vec::with_capacity(nodes.len());
        for node in &nodes {
            let c = std::sync::Arc::strong_count(node).saturating_sub(1);
            if seed_headers {
                node.gc_set_strong(c);
            }
            count.push(c as i64);
        }

        let color = vec![BLACK; nodes.len()];
        FlatGraph {
            nodes,
            roots: root_count,
            count,
            color,
            starts,
            edges,
        }
    }

    /// The distinct roots, for the verify snapshot.
    pub(super) fn root_handles(&self) -> &[ErasedGc] {
        &self.nodes[..self.roots]
    }

    fn kids(&self, i: usize) -> std::ops::Range<usize> {
        self.starts[i] as usize..self.starts[i + 1] as usize
    }

    /// Run trial deletion from every root, write the final counts back to the
    /// headers (every node ends `Black`), and return the outcome plus the
    /// table's handles, which the caller drops inside the reclaim guard.
    // Cost: O(n + e) per pass, four passes, no allocation per node.
    pub(super) fn trial_delete(mut self) -> (FlatOutcome, Vec<ErasedGc>) {
        let mut traced = 0;
        let mut revived = 0;
        let mut work: Vec<u32> = Vec::new();
        // mark gray
        for r in 0..self.roots {
            work.push(r as u32);
            while let Some(i) = work.pop() {
                let i = i as usize;
                if self.color[i] == GRAY {
                    continue;
                }
                self.color[i] = GRAY;
                traced += 1;
                for e in self.kids(i) {
                    let c = self.edges[e];
                    self.count[c as usize] -= 1;
                    work.push(c);
                }
            }
        }
        // scan
        let mut black_work: Vec<u32> = Vec::new();
        for r in 0..self.roots {
            work.push(r as u32);
            while let Some(i) = work.pop() {
                let i = i as usize;
                if self.color[i] != GRAY {
                    continue;
                }
                if self.count[i] > 0 {
                    // Kept alive by an external reference: restore the subgraph.
                    black_work.push(i as u32);
                    while let Some(j) = black_work.pop() {
                        let j = j as usize;
                        if self.color[j] == BLACK {
                            continue;
                        }
                        self.color[j] = BLACK;
                        revived += 1;
                        for e in self.kids(j) {
                            let c = self.edges[e] as usize;
                            self.count[c] += 1;
                            if self.color[c] != BLACK {
                                black_work.push(c as u32);
                            }
                        }
                    }
                } else {
                    self.color[i] = WHITE;
                    for e in self.kids(i) {
                        work.push(self.edges[e]);
                    }
                }
            }
        }
        // collect white
        let mut white_idx: Vec<u32> = Vec::new();
        let mut cycles = 0;
        for r in 0..self.roots {
            if self.color[r] != WHITE {
                continue;
            }
            cycles += 1;
            work.push(r as u32);
            while let Some(i) = work.pop() {
                let i = i as usize;
                if self.color[i] != WHITE {
                    continue;
                }
                self.color[i] = BLACK;
                for e in self.kids(i) {
                    work.push(self.edges[e]);
                }
                white_idx.push(i as u32);
            }
        }
        for (node, &c) in self.nodes.iter().zip(&self.count) {
            node.gc_set_strong(c.max(0) as usize);
            node.gc_set_color(Color::Black);
        }

        let mut is_white = vec![false; self.nodes.len()];
        for &i in &white_idx {
            is_white[i as usize] = true;
        }
        let white = white_idx
            .iter()
            .map(|&i| self.nodes[i as usize].clone())
            .collect();
        let surviving_roots = (0..self.roots)
            .filter(|&r| !is_white[r])
            .map(|r| self.nodes[r].clone())
            .collect();
        (
            FlatOutcome {
                white,
                surviving_roots,
                traced,
                revived,
                cycles,
            },
            self.nodes,
        )
    }
}
