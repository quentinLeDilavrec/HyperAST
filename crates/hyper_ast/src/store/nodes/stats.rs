use std::collections::HashSet;

pub struct NodeStoreStats {
    pub(crate) height_counts: Vec<u32>,
    pub(crate) height_counts_non_dedup: Vec<u32>,
    pub(crate) height_counts_structural: Vec<u32>,
    pub(crate) structurals: HashSet<u32>,
    pub(crate) height_counts_label: Vec<u32>,
    pub(crate) labels: HashSet<u32>,
}

impl Default for NodeStoreStats {
    fn default() -> Self {
        Self {
            height_counts: Vec::with_capacity(100),
            height_counts_non_dedup: Vec::with_capacity(100),
            height_counts_structural: Vec::with_capacity(100),
            structurals: HashSet::with_capacity(100),
            height_counts_label: Vec::with_capacity(100),
            labels: HashSet::with_capacity(100),
        }
    }
}

impl std::fmt::Debug for NodeStoreStats {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut r = f.debug_struct("NodeStoreStats");
        fn lim<T>(v: &[T]) -> &[T] {
            &v[..v.len().min(30)]
        }
        r.field("height_counts", &lim(&self.height_counts_structural));
        r.field("height_counts", &lim(&self.height_counts_label));
        r.field("height_counts", &lim(&self.height_counts));
        r.field(
            "height_counts_non_dedup",
            &lim(&self.height_counts_non_dedup),
        );

        r.finish()
    }
}

impl NodeStoreStats {
    pub fn add_height_non_dedup(&mut self, height: u32) {
        Self::accumulate_height(&mut self.height_counts_non_dedup, height);
    }

    pub fn add_height_dedup(&mut self, height: u32, hashs: crate::hashed::SyntaxNodeHashs<u32>) {
        self.add_height(height);
        self.add_height_label(height, hashs.label);
        self.add_height_structural(height, hashs.structt);
    }

    pub(crate) fn add_height(&mut self, height: u32) {
        Self::accumulate_height(&mut self.height_counts, height);
    }

    pub(crate) fn add_height_structural(&mut self, height: u32, hash: u32) {
        if Self::not_there(&mut self.structurals, hash) {
            Self::accumulate_height(&mut self.height_counts_structural, height);
        }
    }

    pub(crate) fn add_height_label(&mut self, height: u32, hash: u32) {
        if Self::not_there(&mut self.labels, hash) {
            Self::accumulate_height(&mut self.height_counts_label, height);
        }
    }

    pub(crate) fn not_there(hash_set: &mut HashSet<u32>, hash: u32) -> bool {
        if hash_set.contains(&hash) {
            return false;
        }
        hash_set.insert(hash);
        true
    }

    pub(crate) fn accumulate_height(counts: &mut Vec<u32>, height: u32) {
        if counts.len() <= height as usize {
            counts.resize(height as usize + 1, 0);
        }
        counts[height as usize] += 1;
    }
}

/// One line per height, with the number of
/// - `total`: subtrees built, i.e., before deduplication
/// - `unique`: subtrees that were new, i.e., after deduplication
/// - `structural`: subtrees with a structure (kinds only) not seen before
/// - `label`: subtrees with a structure and labels not seen before
impl std::fmt::Display for NodeStoreStats {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let n = [
            &self.height_counts_non_dedup,
            &self.height_counts,
            &self.height_counts_structural,
            &self.height_counts_label,
        ]
        .iter()
        .map(|v| v.len())
        .max()
        .unwrap_or(0);
        let at = |v: &[u32], h: usize| v.get(h).copied().unwrap_or(0);
        writeln!(
            f,
            "{:>6} {:>10} {:>10} {:>7} {:>10} {:>10}",
            "height", "total", "unique", "dedup%", "structural", "label"
        )?;
        let mut sums = [0u64; 4];
        for h in 0..n {
            let row = [
                at(&self.height_counts_non_dedup, h),
                at(&self.height_counts, h),
                at(&self.height_counts_structural, h),
                at(&self.height_counts_label, h),
            ];
            for (s, x) in sums.iter_mut().zip(row) {
                *s += x as u64;
            }
            let dedup = if row[0] == 0 {
                0.0
            } else {
                100.0 * (1.0 - row[1] as f64 / row[0] as f64)
            };
            writeln!(
                f,
                "{:>6} {:>10} {:>10} {:>6.1}% {:>10} {:>10}",
                h, row[0], row[1], dedup, row[2], row[3]
            )?;
        }
        let dedup = 100.0 * (1.0 - sums[1] as f64 / sums[0].max(1) as f64);
        writeln!(
            f,
            "{:>6} {:>10} {:>10} {:>6.1}% {:>10} {:>10}",
            "all", sums[0], sums[1], dedup, sums[2], sums[3]
        )
    }
}
