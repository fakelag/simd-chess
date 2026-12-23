use std::arch::x86_64::*;

use crate::{
    engine::{
        chess_v2::{self, PieceIndex},
        search::{
            eval::{Eval, SCORE_INF},
            search::PV_DEPTH,
        },
    },
    mask_intersects_1bit, pop_ls1b,
    util::{Align64, table_mirror},
};

pub const QA: i16 = 255;
pub const QB: i16 = 64;
pub const QS: i32 = 400;

type PairFeature = u32;

#[rustfmt::skip]
pub const KING_BUCKET_LAYOUT: [usize; 32] = table_mirror(
    [
        7, 7, 7, 7,
        7, 7, 7, 7,
        7, 7, 7, 7,
        7, 7, 7, 7,
        6, 6, 6, 6,
        6, 6, 6, 6,
        4, 4, 5, 5,
        0, 1, 2, 3,
    ],
    4,
);

// #[rustfmt::skip]
// pub const KING_BUCKET_LAYOUT: [usize; 32] = table_mirror(
//     [
//         0, 0, 0, 0,
//         0, 0, 0, 0,
//         0, 0, 0, 0,
//         0, 0, 0, 0,
//         0, 0, 0, 0,
//         0, 0, 0, 0,
//         0, 0, 0, 0,
//         0, 0, 0, 0,
//     ],
//     4,
// );

pub const NUM_INPUT_BUCKETS: usize = const {
    let mut max = 0;
    let mut i = 0;
    while i < KING_BUCKET_LAYOUT.len() {
        if KING_BUCKET_LAYOUT[i] > max {
            max = KING_BUCKET_LAYOUT[i];
        }
        i += 1;
    }
    max + 1
};

const _: () = assert!(768 * NUM_INPUT_BUCKETS <= 1 << 16);

const W_INPUT_BUCKET_MASK: u64 = 0xFFFF_0000_FFFF_0000;

// Per bucket 2 sides x 2 flips, at a stride of offset >> 8 = 3 x bucket (see input_cache_slot)
const INPUT_CACHE_SLOTS: usize = if NUM_INPUT_BUCKETS > 1 {
    NUM_INPUT_BUCKETS * 4 * 3
} else {
    0
};

// rdtsc phase profile of bucket refreshes, printed by the benchmark. Compiles to nothing when off.
pub const REFRESH_PROFILE: bool = false;

pub mod refresh_profile {
    use std::sync::atomic::{AtomicU64, Ordering::Relaxed};

    pub const REFRESHES: usize = 0;
    pub const CACHED_CALLS: usize = 1;
    pub const CACHED_ROWS: usize = 2;
    pub const FULL_REBUILDS: usize = 3;
    pub const CATCH_UPS: usize = 4;
    pub const CATCH_UP_ROWS: usize = 5;
    pub const TICKS_GATHER: usize = 6;
    pub const TICKS_KERNEL: usize = 7;
    pub const TICKS_CHANGED: usize = 8;
    pub const TICKS_OTHER: usize = 9;
    pub const TICKS_FILL_EVAL: usize = 10;
    pub const SCALARS: usize = 11;
    // Per board piece count 0..=32: refreshes, then their total ticks
    pub const PC_REFRESHES: usize = SCALARS;
    pub const PC_TICKS: usize = SCALARS + 33;
    pub const LEN: usize = SCALARS + 66;

    pub static STATS: [AtomicU64; LEN] = [const { AtomicU64::new(0) }; LEN];

    #[inline(always)]
    pub fn add(i: usize, v: u64) {
        if super::REFRESH_PROFILE {
            STATS[i].store(STATS[i].load(Relaxed) + v, Relaxed);
        }
    }

    // rdtscp waits for older instructions, so each phase gets its own tail
    #[inline(always)]
    pub fn now() -> u64 {
        if super::REFRESH_PROFILE {
            unsafe { core::arch::x86_64::__rdtscp(&mut 0) }
        } else {
            0
        }
    }

    pub fn take() -> [u64; LEN] {
        STATS.each_ref().map(|s| s.swap(0, Relaxed))
    }
}

const KING_BUCKETS_LUT: [[u64; 64]; 2] = const {
    let mut lut = [[0; 64]; 2];
    let mut sq = 0;

    while sq < 64 {
        let flip = if sq & 4 != 0 { 7 } else { 0 };
        let file = [0, 1, 2, 3, 3, 2, 1, 0][sq % 8];
        let w_offset = 768 * KING_BUCKET_LAYOUT[(sq / 8) * 4 + file] as u64;
        let b_offset = 768 * KING_BUCKET_LAYOUT[((sq ^ 56) / 8) * 4 + file] as u64;

        lut[0][sq] = flip << 16 | w_offset << 48;
        lut[1][sq] = flip | b_offset << 32;
        sq += 1;
    }

    lut
};

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
struct InputBuckets(u64);

impl InputBuckets {
    const NONE: Self = Self(0);

    #[inline(always)]
    fn from_board(board: &chess_v2::ChessGame) -> Self {
        if NUM_INPUT_BUCKETS == 1 {
            return Self::NONE;
        }

        let bitboards = board.bitboards();
        let w_king = bitboards[PieceIndex::WhiteKing as usize].trailing_zeros() as usize & 63;
        let b_king = bitboards[PieceIndex::BlackKing as usize].trailing_zeros() as usize & 63;

        Self(KING_BUCKETS_LUT[0][w_king] | KING_BUCKETS_LUT[1][b_king])
    }

    #[inline(always)]
    fn with_king(self, b_move: bool, king_sq: u8) -> Self {
        let side_mask = W_INPUT_BUCKET_MASK >> ((b_move as u32) << 4);
        Self((self.0 & !side_mask) | KING_BUCKETS_LUT[b_move as usize][king_sq as usize])
    }

    #[inline(always)]
    fn translate(self, feat: PairFeature) -> PairFeature {
        if NUM_INPUT_BUCKETS == 1 {
            return feat;
        }

        debug_assert!((feat >> 16) < 768 && (feat & 0xFFFF) < 768);

        // Bucket layout packs offsets in high 32 bits and flips into low 32 bits
        // XOR flips both black (bits 0-2) and white (16-18) files.
        // ADD sums both black and white offsets without carrying over as long as
        // 768 * NUM_INPUT_BUCKETS <= 1 << 16 since the max offset is 768 * NB − 1.
        (feat ^ self.0 as u32) + (self.0 >> 32) as u32
    }

    #[inline(always)]
    fn translate_from_piece_square(self, piece_index: u8, square: u8) -> PairFeature {
        let feat = pair_feature_from_piece_square(piece_index, square);
        self.translate(feat)
    }

    #[inline(always)]
    fn flip_and_offset(self, b_move: usize) -> (usize, usize) {
        let bucket = self.0 >> ((b_move ^ 1) << 4);
        (
            (bucket & 0xFFFF) as usize,
            ((bucket >> 32) & 0xFFFF) as usize,
        )
    }
}

const EVAL_ABS_MAX: i32 = (SCORE_INF - PV_DEPTH as Eval) as i32;

const LAZY_NNUE_MAX_PLY: usize = 1024;

macro_rules! feature_safety {
    ($feature_id:expr) => {{
        let feat_id = $feature_id;
        debug_assert!(
            (feat_id as usize) < 768 * NUM_INPUT_BUCKETS,
            "Feature index out of bounds: {}",
            feat_id
        );
        unsafe {
            std::hint::assert_unchecked((feat_id as usize) < 768 * NUM_INPUT_BUCKETS);
        }
        feat_id as usize
    }};
}

#[inline(always)]
fn pair_feature_from_piece_square(piece_index: u8, square: u8) -> PairFeature {
    let is_black = (piece_index & 0b1000) != 0;
    let piece_base = (64 * (NNUE_PIECE_INDICES[(piece_index & 7) as usize])) as u16;

    let square = square as u16;
    let white_feature = [0, 0x180][is_black as usize] + piece_base + square;
    let black_feature = [0x180, 0][is_black as usize] + piece_base + (square ^ 56);

    debug_assert!(
        white_feature < 768,
        "white_feature index out of bounds: {}",
        white_feature
    );
    debug_assert!(
        black_feature < 768,
        "black_feature index out of bounds: {}",
        black_feature
    );
    // Safety: NNUE_PIECE_INDICES <= 5 and square < 64, so both features are at most
    // 0x180 + 5 * 64 + 63 = 767.
    unsafe {
        std::hint::assert_unchecked(white_feature < 768);
        std::hint::assert_unchecked(black_feature < 768);
    }

    ((white_feature as u32) << 16) | (black_feature as u32)
}

#[inline]
fn crelu<const QA: i16>(x: i16) -> i32 {
    i32::from(x).clamp(0, i32::from(QA))
}

#[inline]
fn screlu(x: i16) -> i32 {
    let y = i32::from(x).clamp(0, i32::from(QA));
    y * y
}

#[inline(always)]
fn screlu_dp(acc: __m512i, v: __m512i, weights_x32: __m512i) -> __m512i {
    unsafe {
        let c = _mm512_min_epi16(
            _mm512_max_epi16(v, _mm512_setzero_si512()),
            _mm512_set1_epi16(QA),
        );
        _mm512_dpwssd_epi32(acc, _mm512_mullo_epi16(c, weights_x32), c)
    }
}

#[inline(always)]
fn sum4(accs: [__m512i; 4]) -> __m512i {
    unsafe {
        _mm512_add_epi32(
            _mm512_add_epi32(accs[0], accs[1]),
            _mm512_add_epi32(accs[2], accs[3]),
        )
    }
}

#[inline(always)]
unsafe fn apply_block<const NA: usize, const NS: usize>(
    src_p: *const i16,
    add_p: &[*const i16; NA],
    sub_p: &[*const i16; NS],
    off: usize,
) -> __m512i {
    unsafe {
        let mut v = _mm512_load_si512(src_p.add(off) as *const _);
        let mut a = 0;
        while a < NA {
            v = _mm512_add_epi16(v, _mm512_load_si512(add_p[a].add(off) as *const _));
            a += 1;
        }
        let mut s = 0;
        while s < NS {
            v = _mm512_sub_epi16(v, _mm512_load_si512(sub_p[s].add(off) as *const _));
            s += 1;
        }
        v
    }
}

#[inline(never)]
unsafe fn accumulate_rows<const HS: usize, F>(
    dst_p: *mut i16,
    src_p: *const i16,
    add_p: &[*const i16],
    sub_p: &[*const i16],
    f: F,
) where
    F: Fn(__m512i, usize),
{
    const fn assert_block_size(hs: usize, block_size: usize) {
        assert!(hs % block_size == 0);
        assert!(hs >= block_size);
    }

    const { assert_block_size(HS, 512) }

    // Safety: the caller passes 64-byte aligned pointers to [i16; HS]. dst == src is allowed,
    // but dst must not partially overlap src or a row. f gets each finished register after all
    // loads of its block, so f's stores follow the same rule as dst.
    unsafe {
        for block in 0..HS / 512 {
            let mut accs: [__m512i; 16] = std::array::from_fn(|reg| {
                _mm512_load_si512(src_p.add(block * 512 + 32 * reg) as *const _)
            });

            for i in 0..add_p.len() {
                for reg in 0..16 {
                    accs[reg] = _mm512_add_epi16(
                        accs[reg],
                        _mm512_load_si512(add_p[i].add(block * 512 + 32 * reg) as *const _),
                    );
                }
            }

            for i in 0..sub_p.len() {
                for reg in 0..16 {
                    accs[reg] = _mm512_sub_epi16(
                        accs[reg],
                        _mm512_load_si512(sub_p[i].add(block * 512 + 32 * reg) as *const _),
                    );
                }
            }

            for reg in 0..16 {
                _mm512_store_si512(dst_p.add(block * 512 + 32 * reg) as *mut _, accs[reg]);
                f(accs[reg], block * 512 + 32 * reg);
            }
        }
    }
}

// NNUE_PIECE_INDICES for both colors as a vpermw table (which reads 5 index bits)
const SPT_TO_NNUE_PIECE_INDEX: [u16; 32] = const {
    let mut table = [0; 32];
    let mut i = 0;
    while i < 32 {
        table[i] = NNUE_PIECE_INDICES[i & 7] as u16;
        i += 1;
    }
    table
};

// Maps PieceIndex -> NNUE index
const NNUE_PIECE_INDICES: [usize; 8] = [
    0, // unused
    5, // King
    4, // Queen
    3, // Rook
    2, // Bishop
    1, // Knight
    0, // Pawn
    0, // unused
];

#[derive(Copy, Clone)]
#[repr(C)]
pub struct Network<const HS: usize, const OB: usize>
where
    [(); 2 * HS]:,
{
    feature_weights: [Accumulator<HS, OB>; 768 * NUM_INPUT_BUCKETS],
    feature_bias: Accumulator<HS, OB>,
    output_weights: [[i16; 2 * HS]; OB],
    output_bias: [i16; OB],
}

impl<const HS: usize, const OB: usize> Network<HS, OB>
where
    [(); 2 * HS]:,
{
    #[inline(always)]
    pub fn evaluate_naive(
        &self,
        stm: &Accumulator<HS, OB>,
        ntm: &Accumulator<HS, OB>,
        bucket: u8,
    ) -> i16 {
        let mut output = 0;

        let weights = &self.output_weights[bucket as usize];

        for (&input, &weight) in stm.vals.iter().zip(&weights[..HS]) {
            output += screlu(input) * i32::from(weight);
        }

        for (&input, &weight) in ntm.vals.iter().zip(&weights[HS..]) {
            output += screlu(input) * i32::from(weight);
        }

        output /= i32::from(QA);
        output += i32::from(self.output_bias[bucket as usize]);
        output *= QS;
        output /= i32::from(QA) * i32::from(QB);

        output.clamp(-EVAL_ABS_MAX, EVAL_ABS_MAX) as i16
    }

    #[inline(always)]
    fn finalize(&self, dot: i32, bucket: u8) -> i16 {
        debug_assert!((bucket as usize) < OB);
        let bias = unsafe { *self.output_bias.get_unchecked(bucket as usize) };

        let mut output = dot;
        output /= i32::from(QA);
        output += i32::from(bias);
        output *= QS;
        output /= i32::from(QA) * i32::from(QB);

        output.clamp(-EVAL_ABS_MAX, EVAL_ABS_MAX) as i16
    }

    pub fn assert_output_weights_fit(&self) {
        const MAX_ABS: i32 = i16::MAX as i32 / QA as i32;

        for (bucket, weights) in self.output_weights.iter().enumerate() {
            for (i, &w) in weights.iter().enumerate() {
                assert!(
                    i32::from(w).abs() <= MAX_ABS,
                    "output weight {i} of bucket {bucket} is {w}, |w| must be <= {MAX_ABS} \
                     to keep screlu_dp's i16 product exact",
                );
            }
        }
    }

    #[inline(always)]
    pub fn evaluate(
        &self,
        stm: &Accumulator<HS, OB>,
        ntm: &Accumulator<HS, OB>,
        bucket: u8,
    ) -> i16 {
        assert!(
            HS % 32 == 0,
            "HS must be a multiple of 32 for SIMD evaluation"
        );

        debug_assert!((bucket as usize) < OB);
        let weights = unsafe { self.output_weights.get_unchecked(bucket as usize) };

        let output = self.finalize(Self::screlu_dot(stm, ntm, weights), bucket);

        debug_assert_eq!(
            self.evaluate_naive(stm, ntm, bucket),
            output,
            "NNUE output mismatch"
        );

        output
    }

    #[inline(always)]
    unsafe fn fused_apply_dot_half<const NA: usize, const NS: usize>(
        &self,
        src: &Accumulator<HS, OB>,
        dst: &mut Accumulator<HS, OB>,
        add_ids: [usize; NA],
        sub_ids: [usize; NS],
        w_half: *const i16,
    ) -> __m512i {
        unsafe {
            let src_p = src.vals.as_ptr();
            let dst_p = dst.vals.as_mut_ptr();
            let add_p = add_ids.map(|id| self.feature_weights[id].vals.as_ptr());
            let sub_p = sub_ids.map(|id| self.feature_weights[id].vals.as_ptr());

            let mut accs = [_mm512_setzero_si512(); 4];

            for i in 0..HS / 128 {
                for chunk in 0..4 {
                    let offset = i * 128 + chunk * 32;

                    let block_x32 = apply_block(src_p, &add_p, &sub_p, offset);
                    _mm512_store_si512(dst_p.add(offset) as *mut _, block_x32);

                    accs[chunk] = screlu_dp(
                        accs[chunk],
                        block_x32,
                        _mm512_load_si512(w_half.add(offset) as *const _),
                    );
                }
            }

            sum4(accs)
        }
    }

    #[inline(always)]
    fn evaluate_fused(
        &self,
        buckets: InputBuckets,
        src: &AccumulatorPair<HS, OB>,
        dst: &mut AccumulatorPair<HS, OB>,
        update: &NnueUpdate,
        b_move: bool,
        bucket: u8,
    ) -> i16 {
        assert!(
            HS % 128 == 0,
            "HS must be a multiple of 128 for fused SIMD evaluation"
        );

        debug_assert!((bucket as usize) < OB);
        let weights = unsafe { self.output_weights.get_unchecked(bucket as usize).as_ptr() };

        let (w_white, w_black) = if b_move {
            (unsafe { weights.add(HS) }, weights)
        } else {
            (weights, unsafe { weights.add(HS) })
        };

        let dot = unsafe {
            let (wsum, bsum) = match update {
                NnueUpdate::AddSub((add, sub)) => {
                    let (add, sub) = (buckets.translate(*add), buckets.translate(*sub));
                    let (wa, ba) = (feature_safety!(add >> 16), feature_safety!(add & 0xFFFF));
                    let (ws, bs) = (feature_safety!(sub >> 16), feature_safety!(sub & 0xFFFF));
                    (
                        self.fused_apply_dot_half(
                            &src.accs[0],
                            &mut dst.accs[0],
                            [wa],
                            [ws],
                            w_white,
                        ),
                        self.fused_apply_dot_half(
                            &src.accs[1],
                            &mut dst.accs[1],
                            [ba],
                            [bs],
                            w_black,
                        ),
                    )
                }
                NnueUpdate::AddSubSub((add, sub1, sub2)) => {
                    let add = buckets.translate(*add);
                    let (sub1, sub2) = (buckets.translate(*sub1), buckets.translate(*sub2));
                    let (wa, ba) = (feature_safety!(add >> 16), feature_safety!(add & 0xFFFF));
                    let (ws1, bs1) = (feature_safety!(sub1 >> 16), feature_safety!(sub1 & 0xFFFF));
                    let (ws2, bs2) = (feature_safety!(sub2 >> 16), feature_safety!(sub2 & 0xFFFF));
                    (
                        self.fused_apply_dot_half(
                            &src.accs[0],
                            &mut dst.accs[0],
                            [wa],
                            [ws1, ws2],
                            w_white,
                        ),
                        self.fused_apply_dot_half(
                            &src.accs[1],
                            &mut dst.accs[1],
                            [ba],
                            [bs1, bs2],
                            w_black,
                        ),
                    )
                }
                NnueUpdate::AddAddSubSub((add1, add2, sub1, sub2)) => {
                    std::hint::cold_path();
                    self.add2_sub2_fused_noinline(
                        buckets, src, dst, *add1, *add2, *sub1, *sub2, w_white, w_black,
                    )
                }
            };

            _mm512_reduce_add_epi32(_mm512_add_epi32(wsum, bsum))
        };

        let output = self.finalize(dot, bucket);

        debug_assert_eq!(
            {
                let stm = &dst.accs[b_move as usize];
                let ntm = &dst.accs[!b_move as usize];

                self.evaluate_naive(stm, ntm, bucket)
            },
            output,
            "NNUE fused output mismatch"
        );

        output
    }

    #[inline(never)]
    fn add2_sub2_fused_noinline(
        &self,
        buckets: InputBuckets,
        src: &AccumulatorPair<HS, OB>,
        dst: &mut AccumulatorPair<HS, OB>,
        add1: u32,
        add2: u32,
        sub1: u32,
        sub2: u32,
        w_white: *const i16,
        w_black: *const i16,
    ) -> (__m512i, __m512i) {
        unsafe {
            let (add1, add2) = (buckets.translate(add1), buckets.translate(add2));
            let (sub1, sub2) = (buckets.translate(sub1), buckets.translate(sub2));
            let (wa1, ba1) = (feature_safety!(add1 >> 16), feature_safety!(add1 & 0xFFFF));
            let (wa2, ba2) = (feature_safety!(add2 >> 16), feature_safety!(add2 & 0xFFFF));
            let (ws1, bs1) = (feature_safety!(sub1 >> 16), feature_safety!(sub1 & 0xFFFF));
            let (ws2, bs2) = (feature_safety!(sub2 >> 16), feature_safety!(sub2 & 0xFFFF));
            (
                self.fused_apply_dot_half(
                    &src.accs[0],
                    &mut dst.accs[0],
                    [wa1, wa2],
                    [ws1, ws2],
                    w_white,
                ),
                self.fused_apply_dot_half(
                    &src.accs[1],
                    &mut dst.accs[1],
                    [ba1, ba2],
                    [bs1, bs2],
                    w_black,
                ),
            )
        }
    }

    #[inline(always)]
    fn screlu_dot(
        stm: &Accumulator<HS, OB>,
        ntm: &Accumulator<HS, OB>,
        weights: &[i16; 2 * HS],
    ) -> i32 {
        debug_assert!(HS % 128 == 0);

        unsafe {
            let stm_p = stm.vals.as_ptr();
            let ntm_p = ntm.vals.as_ptr();
            let w_stm = weights.as_ptr();
            let w_ntm = w_stm.add(HS);

            let mut stm_accs = [_mm512_setzero_si512(); 4];
            let mut ntm_accs = [_mm512_setzero_si512(); 4];

            for i in 0..HS / 128 {
                for chunk in 0..4 {
                    let offset = i * 128 + chunk * 32;
                    stm_accs[chunk] = screlu_dp(
                        stm_accs[chunk],
                        _mm512_load_si512(stm_p.add(offset) as *const _),
                        _mm512_load_si512(w_stm.add(offset) as *const _),
                    );
                    ntm_accs[chunk] = screlu_dp(
                        ntm_accs[chunk],
                        _mm512_load_si512(ntm_p.add(offset) as *const _),
                        _mm512_load_si512(w_ntm.add(offset) as *const _),
                    );
                }
            }

            _mm512_reduce_add_epi32(_mm512_add_epi32(sum4(stm_accs), sum4(ntm_accs)))
        }
    }
}

#[derive(Debug, Copy, Clone, PartialEq, Eq)]
#[repr(C, align(64))]
pub struct Accumulator<const HS: usize, const OB: usize> {
    vals: [i16; HS],
}

impl<const HS: usize, const OB: usize> Accumulator<HS, OB>
where
    [(); 2 * HS]:,
{
    #[inline(always)]
    pub fn new(net: &Network<HS, OB>) -> Self {
        net.feature_bias
    }

    #[inline(always)]
    pub fn add_feature(&mut self, feature_idx: usize, net: &Network<HS, OB>) {
        for (i, d) in self
            .vals
            .iter_mut()
            .zip(&net.feature_weights[feature_idx].vals)
        {
            *i += *d
        }
    }
}

#[derive(Debug, Copy, Clone)]
#[repr(align(64))]
pub struct AccumulatorCache<const HS: usize, const OB: usize> {
    acc: Accumulator<HS, OB>,
    board: [u8; 64],
}

impl<const HS: usize, const OB: usize> AccumulatorCache<HS, OB> {
    pub fn new() -> Self {
        Self {
            acc: Accumulator { vals: [0; HS] },
            board: [0; 64],
        }
    }
}

#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub struct AccumulatorPair<const HS: usize, const OB: usize> {
    accs: [Accumulator<HS, OB>; 2],
}

impl<const HS: usize, const OB: usize> AccumulatorPair<HS, OB>
where
    [(); 2 * HS]:,
{
    pub fn new() -> Self {
        Self {
            accs: [Accumulator { vals: [0; HS] }; 2],
        }
    }

    pub fn load(&mut self, board: &chess_v2::ChessGame, net: &Network<HS, OB>) {
        let bitboards = board.bitboards();

        self.accs[0] = Accumulator::new(net);
        self.accs[1] = Accumulator::new(net);

        let buckets = InputBuckets::from_board(board);
        let mut piece_ids = chess_v2::PIECE_BITMASK;

        while piece_ids != 0 {
            let piece_id = pop_ls1b!(piece_ids) as usize;
            let mut board = bitboards[piece_id];

            while board != 0 {
                let sq_index = pop_ls1b!(board) as usize;
                self.add_piece(buckets, piece_id, sq_index, net);
            }
        }
    }

    #[inline(never)]
    fn apply_from<const NA: usize, const NS: usize>(
        &mut self,
        buckets: InputBuckets,
        src: &AccumulatorPair<HS, OB>,
        adds: [PairFeature; NA],
        subs: [PairFeature; NS],
        net: &Network<HS, OB>,
    ) {
        assert!(HS % 128 == 0, "HS must be a multiple of 128 for SIMD apply");

        let adds = adds.map(|pf| buckets.translate(pf));
        let subs = subs.map(|pf| buckets.translate(pf));

        let w_add_p = adds.map(|pf| net.feature_weights[feature_safety!(pf >> 16)].vals.as_ptr());
        let b_add_p = adds.map(|pf| {
            net.feature_weights[feature_safety!(pf & 0xFFFF)]
                .vals
                .as_ptr()
        });
        let w_sub_p = subs.map(|pf| net.feature_weights[feature_safety!(pf >> 16)].vals.as_ptr());
        let b_sub_p = subs.map(|pf| {
            net.feature_weights[feature_safety!(pf & 0xFFFF)]
                .vals
                .as_ptr()
        });

        let src_w = src.accs[0].vals.as_ptr();
        let src_b = src.accs[1].vals.as_ptr();
        let dst_w = self.accs[0].vals.as_mut_ptr();
        let dst_b = self.accs[1].vals.as_mut_ptr();

        for i in 0..HS / 128 {
            for chunk in 0..4 {
                let offset = i * 128 + chunk * 32;
                unsafe {
                    _mm512_store_si512(
                        dst_w.add(offset) as *mut _,
                        apply_block(src_w, &w_add_p, &w_sub_p, offset),
                    );
                    _mm512_store_si512(
                        dst_b.add(offset) as *mut _,
                        apply_block(src_b, &b_add_p, &b_sub_p, offset),
                    );
                }
            }
        }
    }

    #[inline(never)]
    fn apply_from_noinline<const NA: usize, const NS: usize>(
        &mut self,
        buckets: InputBuckets,
        src: &AccumulatorPair<HS, OB>,
        adds: [PairFeature; NA],
        subs: [PairFeature; NS],
        net: &Network<HS, OB>,
    ) {
        self.apply_from(buckets, src, adds, subs, net)
    }

    #[inline(always)]
    fn add_piece(
        &mut self,
        buckets: InputBuckets,
        piece_id: usize,
        to_sq: usize,
        net: &Network<HS, OB>,
    ) {
        debug_assert!(
            piece_id != PieceIndex::WhiteNullPiece as usize
                && piece_id != PieceIndex::WhitePad as usize
                && piece_id != PieceIndex::BlackNullPiece as usize
                && piece_id != PieceIndex::BlackPad as usize
        );

        let pf = buckets.translate(pair_feature_from_piece_square(piece_id as u8, to_sq as u8));

        self.accs[0].add_feature((pf >> 16) as usize, net);
        self.accs[1].add_feature((pf & 0xFFFF) as usize, net);
    }
}

#[derive(Debug, Clone, Copy)]
pub enum NnueUpdate {
    AddSub((u32, u32)),
    AddSubSub((u32, u32, u32)),
    AddAddSubSub((u32, u32, u32, u32)),
}

impl NnueUpdate {
    #[inline(always)]
    pub fn quiet(from_piece_id: u8, to_piece_id: u8, from_sq: u8, to_sq: u8) -> Self {
        let sub = pair_feature_from_piece_square(from_piece_id, from_sq);
        let add = pair_feature_from_piece_square(to_piece_id, to_sq);

        NnueUpdate::AddSub((add, sub))
    }

    #[inline(always)]
    pub fn capture(
        from_piece_id: u8,
        to_piece_id: u8,
        from_sq: u8,
        to_sq: u8,
        captured_piece_id: u8,
        captured_sq: u8,
    ) -> Self {
        let add = pair_feature_from_piece_square(to_piece_id, to_sq);
        let sub1 = pair_feature_from_piece_square(from_piece_id, from_sq);
        let sub2 = pair_feature_from_piece_square(captured_piece_id, captured_sq);
        NnueUpdate::AddSubSub((add, sub1, sub2))
    }

    #[inline(always)]
    pub fn castle(
        rook_piece_id: u8,
        rook_from_sq: u8,
        rook_to_sq: u8,
        king_piece_id: u8,
        king_from_sq: u8,
        king_to_sq: u8,
    ) -> Self {
        let add1 = pair_feature_from_piece_square(rook_piece_id, rook_to_sq);
        let add2 = pair_feature_from_piece_square(king_piece_id, king_to_sq);
        let sub1 = pair_feature_from_piece_square(rook_piece_id, rook_from_sq);
        let sub2 = pair_feature_from_piece_square(king_piece_id, king_from_sq);
        NnueUpdate::AddAddSubSub((add1, add2, sub1, sub2))
    }
}

pub trait UpdatableNnue {
    fn make_move(&mut self, mv: NnueUpdate, board: &chess_v2::ChessGame);
    fn rollback_move(&mut self);
}

#[repr(C, align(64))]
pub struct AlignedBytes<const N: usize>(pub [u8; N]);

pub struct LazyNnue<const HS: usize, const OB: usize>
where
    [(); 2 * HS]:,
{
    accumulators: Vec<AccumulatorPair<HS, OB>>,

    updates_len: usize,
    applied_len: usize,
    updates: [NnueUpdate; LAZY_NNUE_MAX_PLY],
    applied_accumulators: [usize; LAZY_NNUE_MAX_PLY],

    input_buckets: [InputBuckets; LAZY_NNUE_MAX_PLY + 1],

    // Entries persist across load() calls so each LazyNnue must use only one net
    input_cache: Box<[AccumulatorCache<HS, OB>; INPUT_CACHE_SLOTS]>,

    // Add & sub buffers for row accumulating nnue updates
    add_buffer: [*const i16; 2 * LAZY_NNUE_MAX_PLY],
    sub_buffer: [*const i16; 2 * LAZY_NNUE_MAX_PLY],
}

impl<const HS: usize, const OB: usize> LazyNnue<HS, OB>
where
    [(); 2 * HS]:,
{
    pub fn heap_alloc() -> Box<Self> {
        unsafe {
            let layout = std::alloc::Layout::new::<Self>();
            let ptr = std::alloc::alloc(layout) as *mut Self;

            let mut accumulators = Vec::with_capacity(LAZY_NNUE_MAX_PLY);

            for _ in 0..LAZY_NNUE_MAX_PLY {
                accumulators.push(AccumulatorPair::new());
            }

            (&raw mut (*ptr).accumulators).write(accumulators);
            (&raw mut (*ptr).updates).write([NnueUpdate::AddSub((0, 0)); LAZY_NNUE_MAX_PLY]);
            (&raw mut (*ptr).updates_len).write(0);
            (&raw mut (*ptr).applied_accumulators).write([0; LAZY_NNUE_MAX_PLY]);
            (&raw mut (*ptr).applied_len).write(0);
            (&raw mut (*ptr).input_buckets).write([InputBuckets::NONE; LAZY_NNUE_MAX_PLY + 1]);
            // Safety: AccumulatorCache only holds integer arrays, so all-zero bytes are a valid
            // value, equal to AccumulatorCache::new().
            (&raw mut (*ptr).input_cache).write(Box::new_zeroed().assume_init());
            (&raw mut (*ptr).add_buffer).write([std::ptr::null(); 2 * LAZY_NNUE_MAX_PLY]);
            (&raw mut (*ptr).sub_buffer).write([std::ptr::null(); 2 * LAZY_NNUE_MAX_PLY]);

            Box::from_raw(ptr)
        }
    }

    pub fn load(&mut self, board: &chess_v2::ChessGame, net: &Network<HS, OB>) {
        debug_assert!(self.updates_len == 0);

        self.applied_accumulators[0] = 0;
        self.applied_len = 1;

        self.accumulators[0].load(board, net);
        self.updates_len = 0;

        if NUM_INPUT_BUCKETS > 1 {
            self.input_buckets[0] = InputBuckets::from_board(board);

            let main_slot_white = Self::input_cache_slot(self.input_buckets[0], 0);
            let main_slot_black = Self::input_cache_slot(self.input_buckets[0], 1);

            self.input_cache[main_slot_white].acc.vals = self.accumulators[0].accs[0].vals;
            self.input_cache[main_slot_black].acc.vals = self.accumulators[0].accs[1].vals;

            self.input_cache[main_slot_white].board = *board.spt();
            self.input_cache[main_slot_black].board = *board.spt();
        }
    }

    #[inline(always)]
    pub fn evaluate(
        &mut self,
        net: &Network<HS, OB>,
        board: &chess_v2::ChessGame,
        bucket: u8,
    ) -> i16 {
        debug_assert!(self.applied_len > 0 && self.applied_len <= LAZY_NNUE_MAX_PLY);

        // Safety: load() seeds one entry and rollback never pops below it.
        let start = unsafe {
            *self
                .applied_accumulators
                .get_unchecked(self.applied_len - 1)
        };

        debug_assert!(start <= self.updates_len);
        debug_assert!(start < LAZY_NNUE_MAX_PLY);
        debug_assert!(self.updates_len < LAZY_NNUE_MAX_PLY);
        debug_assert!(self.accumulators.len() == LAZY_NNUE_MAX_PLY);

        unsafe { std::hint::assert_unchecked(self.accumulators.len() == LAZY_NNUE_MAX_PLY) };

        let ply = self.updates_len.min(LAZY_NNUE_MAX_PLY - 1);

        let b_move = board.b_move();

        debug_assert!(
            NUM_INPUT_BUCKETS == 1 || self.input_buckets[ply] == InputBuckets::from_board(board)
        );

        if ply > start {
            let (buckets, refresh) = if NUM_INPUT_BUCKETS == 1 {
                (InputBuckets::NONE, false)
            } else {
                // Safety: start <= ply < LAZY_NNUE_MAX_PLY < input_buckets.len().
                let (start_buckets, ply_buckets) = unsafe {
                    (
                        *self.input_buckets.get_unchecked(start),
                        *self.input_buckets.get_unchecked(ply),
                    )
                };
                (ply_buckets, start_buckets != ply_buckets)
            };

            if !refresh {
                for i in start + 1..ply {
                    let update = unsafe { self.updates.get_unchecked(i - 1) };

                    let (prev, acc) = unsafe { self.accumulators.split_at_mut_unchecked(i) };

                    debug_assert!(
                        !prev.is_empty(),
                        "No previous accumulator for ply {}, cannot apply update",
                        i
                    );
                    debug_assert!(
                        !acc.is_empty(),
                        "No accumulator allocated for ply {}, cannot apply update",
                        i
                    );

                    let prev = unsafe { prev.last().unwrap_unchecked() };

                    // assert!(
                    //     acc.first_mut().is_some(),
                    //     "Accumulator not allocated for ply {}",
                    //     i
                    // );

                    let acc = unsafe { acc.first_mut().unwrap_unchecked() };

                    match update {
                        NnueUpdate::AddSub((add, sub)) => {
                            acc.apply_from(buckets, prev, [*add], [*sub], net);
                        }
                        NnueUpdate::AddSubSub((add, sub1, sub2)) => {
                            acc.apply_from(buckets, prev, [*add], [*sub1, *sub2], net);
                        }
                        NnueUpdate::AddAddSubSub((add1, add2, sub1, sub2)) => {
                            std::hint::cold_path();
                            acc.apply_from_noinline(
                                buckets,
                                prev,
                                [*add1, *add2],
                                [*sub1, *sub2],
                                net,
                            );
                        }
                    }

                    // Safety: i < ply < input_buckets.len().
                    let same_buckets = NUM_INPUT_BUCKETS == 1
                        || unsafe { *self.input_buckets.get_unchecked(i) } == buckets;

                    debug_assert!(self.applied_len < LAZY_NNUE_MAX_PLY);
                    unsafe {
                        *self
                            .applied_accumulators
                            .get_unchecked_mut(self.applied_len) = i
                    };

                    self.applied_len += same_buckets as usize;
                }

                let update = unsafe { self.updates.get_unchecked(ply - 1) };
                let (prev, acc) = unsafe { self.accumulators.split_at_mut_unchecked(ply) };

                debug_assert!(!prev.is_empty());
                debug_assert!(!acc.is_empty());

                // Safety: ply > start >= 0 so both sides of the split are non-empty.
                let prev = unsafe { prev.last().unwrap_unchecked() };
                let acc = unsafe { acc.first_mut().unwrap_unchecked() };

                let output = net.evaluate_fused(buckets, prev, acc, update, b_move, bucket);
                debug_assert!(self.applied_len < LAZY_NNUE_MAX_PLY);
                unsafe {
                    *self
                        .applied_accumulators
                        .get_unchecked_mut(self.applied_len) = ply
                };
                self.applied_len += 1;
                debug_assert!(self.debug_accumulator_matches(ply, board, net));
                output
            } else {
                std::hint::cold_path();
                debug_assert!(NUM_INPUT_BUCKETS > 1);
                self.evaluate_bucket_refresh(board, start, ply, bucket, net)
            }
        } else {
            debug_assert!(self.debug_accumulator_matches(ply, board, net));
            let pair = unsafe { self.accumulators.get_unchecked(ply) };

            let stm = &pair.accs[b_move as usize];
            let ntm = &pair.accs[!b_move as usize];
            net.evaluate(stm, ntm, bucket)
        }
    }

    #[inline(never)]
    fn evaluate_bucket_refresh(
        &mut self,
        board: &chess_v2::ChessGame,
        start: usize,
        ply: usize,
        output_bucket: u8,
        net: &Network<HS, OB>,
    ) -> i16 {
        let t_start = refresh_profile::now();

        debug_assert!(start < ply && ply < LAZY_NNUE_MAX_PLY);
        // Safety: evaluate refreshes only when ply > start, and it clamps ply below
        // LAZY_NNUE_MAX_PLY.
        unsafe { std::hint::assert_unchecked(start < ply && ply < LAZY_NNUE_MAX_PLY) };

        // Safety: start < ply < LAZY_NNUE_MAX_PLY < input_buckets.len().
        let (start_buckets, ply_buckets) = unsafe {
            (
                *self.input_buckets.get_unchecked(start),
                *self.input_buckets.get_unchecked(ply),
            )
        };

        let bucket_diff = start_buckets.0 ^ ply_buckets.0;
        let w_reload = bucket_diff & W_INPUT_BUCKET_MASK != 0;
        let b_reload = bucket_diff & (W_INPUT_BUCKET_MASK >> 16) != 0;
        debug_assert!(w_reload || b_reload);

        let piece_count = self.refresh_accumulator_cached(ply, ply_buckets, board, b_reload, net);
        let t_changed = refresh_profile::now();

        if w_reload == b_reload {
            self.refresh_accumulator_cached(ply, ply_buckets, board, false, net);
        } else {
            let mut add_count = 0;
            let mut sub_count = 0;

            let get_row = |feat: u32| -> *const i16 {
                net.feature_weights[feature_safety!((feat >> ((b_reload as u16) << 4)) & 0xFFFF)]
                    .vals
                    .as_ptr()
            };

            for i in start..ply {
                debug_assert!(
                    add_count + 2 <= self.add_buffer.len()
                        && sub_count + 2 <= self.sub_buffer.len()
                );
                // Safety: i < ply < updates.len(). Each update pushes at most two rows per
                // buffer, so every index stays below 2 * (ply - start) < 2 * LAZY_NNUE_MAX_PLY.
                unsafe {
                    match *self.updates.get_unchecked(i) {
                        NnueUpdate::AddSub((add, sub)) => {
                            let add_feat = ply_buckets.translate(add);
                            let sub_feat = ply_buckets.translate(sub);

                            *self.add_buffer.get_unchecked_mut(add_count) = get_row(add_feat);
                            *self.sub_buffer.get_unchecked_mut(sub_count) = get_row(sub_feat);
                            add_count += 1;
                            sub_count += 1;
                        }
                        NnueUpdate::AddSubSub((add, sub1, sub2)) => {
                            let add_feat = ply_buckets.translate(add);
                            let sub1_feat = ply_buckets.translate(sub1);
                            let sub2_feat = ply_buckets.translate(sub2);

                            *self.add_buffer.get_unchecked_mut(add_count) = get_row(add_feat);
                            *self.sub_buffer.get_unchecked_mut(sub_count) = get_row(sub1_feat);
                            *self.sub_buffer.get_unchecked_mut(sub_count + 1) = get_row(sub2_feat);
                            add_count += 1;
                            sub_count += 2;
                        }
                        NnueUpdate::AddAddSubSub((add1, add2, sub1, sub2)) => {
                            let add1_feat = ply_buckets.translate(add1);
                            let add2_feat = ply_buckets.translate(add2);
                            let sub1_feat = ply_buckets.translate(sub1);
                            let sub2_feat = ply_buckets.translate(sub2);

                            *self.add_buffer.get_unchecked_mut(add_count) = get_row(add1_feat);
                            *self.add_buffer.get_unchecked_mut(add_count + 1) = get_row(add2_feat);
                            *self.sub_buffer.get_unchecked_mut(sub_count) = get_row(sub1_feat);
                            *self.sub_buffer.get_unchecked_mut(sub_count + 1) = get_row(sub2_feat);
                            add_count += 2;
                            sub_count += 2;
                        }
                    }
                }
            }

            if REFRESH_PROFILE {
                use refresh_profile::*;
                add(CATCH_UPS, 1);
                add(CATCH_UP_ROWS, (add_count + sub_count) as u64);
            }

            debug_assert!(add_count <= self.add_buffer.len() && sub_count <= self.sub_buffer.len());
            // Safety: start < ply < accumulators.len(), so dst and src are distinct align(64)
            // accumulators, disjoint from the net's rows. The buffer slices were bounded above.
            unsafe {
                let [start_acc, ply_acc] =
                    self.accumulators.get_disjoint_unchecked_mut([start, ply]);

                accumulate_rows::<HS, _>(
                    ply_acc.accs[!b_reload as usize].vals.as_mut_ptr(),
                    start_acc.accs[!b_reload as usize].vals.as_ptr(),
                    self.add_buffer.get_unchecked(..add_count),
                    self.sub_buffer.get_unchecked(..sub_count),
                    |_, _| {},
                );
            }
        }

        let t_other = refresh_profile::now();

        // Walk and construct acc back until the bucket change move

        let buckets = self.input_buckets[ply];
        let mut first = ply;

        while first - 1 > start && self.input_buckets[first - 1] == buckets {
            first -= 1;
        }

        for i in (first..ply).rev() {
            // Safety: start < i < ply < accumulators.len(), so both split halves are non-empty.
            let (acc, next) = unsafe {
                let (prev, next) = self.accumulators.split_at_mut_unchecked(i + 1);
                (
                    prev.last_mut().unwrap_unchecked(),
                    next.first().unwrap_unchecked(),
                )
            };

            match self.updates[i] {
                NnueUpdate::AddSub((add, sub)) => {
                    acc.apply_from(buckets, next, [sub], [add], net);
                }
                NnueUpdate::AddSubSub((add, sub1, sub2)) => {
                    acc.apply_from(buckets, next, [sub1, sub2], [add], net);
                }
                NnueUpdate::AddAddSubSub((add1, add2, sub1, sub2)) => {
                    std::hint::cold_path();
                    acc.apply_from_noinline(buckets, next, [sub1, sub2], [add1, add2], net);
                }
            }
        }

        for i in first..=ply {
            debug_assert!(self.applied_len < LAZY_NNUE_MAX_PLY);
            // Safety: the stack is strictly increasing and every entry is < i,
            // so applied_len <= i < LAZY_NNUE_MAX_PLY.
            unsafe {
                *self
                    .applied_accumulators
                    .get_unchecked_mut(self.applied_len) = i
            };
            self.applied_len += 1;
        }

        debug_assert!(self.debug_accumulator_matches(ply, board, net));

        // Safety: ply < LAZY_NNUE_MAX_PLY == accumulators.len().
        let pair = unsafe { self.accumulators.get_unchecked(ply) };
        let b_move = board.b_move();

        let stm = &pair.accs[b_move as usize];
        let ntm = &pair.accs[!b_move as usize];

        let output = net.evaluate(stm, ntm, output_bucket);

        if REFRESH_PROFILE {
            use refresh_profile::*;
            let t_end = now();
            let pc = (piece_count as usize).min(32);
            add(REFRESHES, 1);
            add(TICKS_CHANGED, t_changed - t_start);
            add(TICKS_OTHER, t_other - t_changed);
            add(TICKS_FILL_EVAL, t_end - t_other);
            add(PC_REFRESHES + pc, 1);
            add(PC_TICKS + pc, t_end - t_start);
        }

        output
    }

    fn refresh_accumulator_cached(
        &mut self,
        ply: usize,
        buckets: InputBuckets,
        board: &chess_v2::ChessGame,
        b_reload: bool,
        net: &Network<HS, OB>,
    ) -> u32 {
        let t_start = refresh_profile::now();

        let (bucket_flip, bucket_offset) = buckets.flip_and_offset(b_reload as usize);

        // Safety: input_cache_slot is < INPUT_CACHE_SLOTS.
        let input_cache = unsafe {
            self.input_cache
                .get_unchecked_mut(Self::input_cache_slot(buckets, b_reload as usize))
        };

        let mut add_buf = Align64([std::mem::MaybeUninit::<*const i16>::uninit(); 32]);
        let mut sub_buf = Align64([std::mem::MaybeUninit::<*const i16>::uninit(); 32]);

        let cache_acc = input_cache.acc.vals.as_mut_ptr();

        let (base_weights, add_count, sub_count, use_cache, piece_count) = unsafe {
            let const_square_indices_x64 = _mm512_setr_epi64(
                0x0706050403020100,
                0x0F0E0D0C0B0A0908,
                0x1716151413121110,
                0x1F1E1D1C1B1A1918,
                0x2726252423222120,
                0x2F2E2D2C2B2A2928,
                0x3736353433323130,
                0x3F3E3D3C3B3A3938,
            );
            let bucket_offset_x32 = _mm512_set1_epi16(bucket_offset as u16 as i16);

            // 1's for black, 0's for white
            let reload_side_mask = 0u32.wrapping_sub(b_reload as _);

            let feat_square_flip_x32 =
                _mm512_set1_epi16(((56u32 & reload_side_mask) ^ (bucket_flip as u32)) as i16);

            let cache_board_x64 = _mm512_load_si512(input_cache.board.as_ptr() as *const _);
            let board_x64 = _mm512_loadu_si512(board.spt().as_ptr() as *const _);

            let change_mask = _mm512_cmpneq_epi8_mask(cache_board_x64, board_x64);
            let piece_mask = _mm512_cmpneq_epi8_mask(board_x64, _mm512_setzero_si512());
            let cache_piece_mask = _mm512_cmpneq_epi8_mask(cache_board_x64, _mm512_setzero_si512());

            let cache_add_mask = change_mask & piece_mask;
            let cache_sub_mask = change_mask & cache_piece_mask;

            let piece_count = piece_mask.count_ones();
            let cache_diff = cache_add_mask.count_ones() + cache_sub_mask.count_ones();

            let use_cache = cache_diff < piece_count;

            let (base_weights, add_mask, sub_mask) = if use_cache {
                (cache_acc as *const i16, cache_add_mask, cache_sub_mask)
            } else {
                (net.feature_bias.vals.as_ptr(), piece_mask, 0)
            };

            // @todo - Slow path for custom boards with more than 32 pieces
            debug_assert!(piece_count < 33, "piece_count must be less than 33");
            debug_assert!(add_mask.count_ones() < 33, "add_mask must be less than 33");
            debug_assert!(sub_mask.count_ones() < 33, "sub_mask must be less than 33");
            std::hint::assert_unchecked(piece_count < 33);
            std::hint::assert_unchecked(add_mask.count_ones() < 33);
            std::hint::assert_unchecked(sub_mask.count_ones() < 33);

            let feat_add_squares_x32 = _mm512_cvtepu8_epi16(_mm512_castsi512_si256(
                _mm512_maskz_compress_epi8(add_mask, const_square_indices_x64),
            ));
            let feat_sub_squares_x32 = _mm512_cvtepu8_epi16(_mm512_castsi512_si256(
                _mm512_maskz_compress_epi8(sub_mask, const_square_indices_x64),
            ));

            let add_x32 = _mm512_cvtepu8_epi16(_mm512_castsi512_si256(_mm512_maskz_compress_epi8(
                add_mask, board_x64,
            )));
            let sub_x32 = _mm512_cvtepu8_epi16(_mm512_castsi512_si256(_mm512_maskz_compress_epi8(
                sub_mask,
                cache_board_x64,
            )));
            let add_black_mask = _mm512_test_epi16_mask(add_x32, _mm512_set1_epi16(0b1000));
            let sub_black_mask = _mm512_test_epi16_mask(sub_x32, _mm512_set1_epi16(0b1000));

            let nnue_piece_indices_x32 =
                _mm512_loadu_si512(SPT_TO_NNUE_PIECE_INDEX.as_ptr() as *const _);
            let feat_add_x32 = _mm512_permutexvar_epi16(add_x32, nnue_piece_indices_x32);
            let feat_sub_x32 = _mm512_permutexvar_epi16(sub_x32, nnue_piece_indices_x32);

            let feat_add_piece_x32 = _mm512_slli_epi16(feat_add_x32, 6);
            let feat_sub_piece_x32 = _mm512_slli_epi16(feat_sub_x32, 6);

            let feat_add_piece_square_x32 =
                _mm512_add_epi16(feat_add_piece_x32, feat_add_squares_x32);
            let feat_sub_piece_square_x32 =
                _mm512_add_epi16(feat_sub_piece_x32, feat_sub_squares_x32);

            let feat_add_x32 = _mm512_add_epi16(
                _mm512_xor_si512(
                    _mm512_mask_add_epi16(
                        feat_add_piece_square_x32,
                        add_black_mask ^ reload_side_mask,
                        feat_add_piece_square_x32,
                        _mm512_set1_epi16(0x180),
                    ),
                    feat_square_flip_x32,
                ),
                bucket_offset_x32,
            );
            let feat_sub_x32 = _mm512_add_epi16(
                _mm512_xor_si512(
                    _mm512_mask_add_epi16(
                        feat_sub_piece_square_x32,
                        sub_black_mask ^ reload_side_mask,
                        feat_sub_piece_square_x32,
                        _mm512_set1_epi16(0x180),
                    ),
                    feat_square_flip_x32,
                ),
                bucket_offset_x32,
            );

            let weight_ptr_x8 = _mm512_set1_epi64(net.feature_weights.as_ptr() as i64);
            let weight_offset_x8 = _mm512_set1_epi64((HS * 2) as i64);

            let store_x8 = |buf: *mut __m512i, vec_x32: __m128i| {
                _mm512_store_si512(
                    buf,
                    _mm512_add_epi64(
                        _mm512_mul_epu32(_mm512_cvtepu16_epi64(vec_x32), weight_offset_x8),
                        weight_ptr_x8,
                    ),
                );
            };

            let add_p = add_buf.0.as_mut_ptr().cast();
            let sub_p = sub_buf.0.as_mut_ptr().cast();

            store_x8(add_p, _mm512_extracti32x4_epi32(feat_add_x32, 0));
            store_x8(add_p.add(1), _mm512_extracti32x4_epi32(feat_add_x32, 1));
            store_x8(add_p.add(2), _mm512_extracti32x4_epi32(feat_add_x32, 2));
            store_x8(add_p.add(3), _mm512_extracti32x4_epi32(feat_add_x32, 3));

            store_x8(sub_p, _mm512_extracti32x4_epi32(feat_sub_x32, 0));
            store_x8(sub_p.add(1), _mm512_extracti32x4_epi32(feat_sub_x32, 1));
            store_x8(sub_p.add(2), _mm512_extracti32x4_epi32(feat_sub_x32, 2));
            store_x8(sub_p.add(3), _mm512_extracti32x4_epi32(feat_sub_x32, 3));

            let add_count = add_mask.count_ones() as usize;
            let sub_count = sub_mask.count_ones() as usize;

            (base_weights, add_count, sub_count, use_cache, piece_count)
        };

        // Safety: the first add_count and sub_count row pointers were written above. dst is
        // acc[ply] and the closure stores onto this entry's acc (64-byte aligned [i16; HS] arrays
        // that are disjoint from each other). src is the bias or that same acc.
        unsafe {
            // Safety: ply < LAZY_NNUE_MAX_PLY == accumulators.len().
            let pair = self.accumulators.get_unchecked_mut(ply);
            let dst = pair.accs[b_reload as usize].vals.as_mut_ptr();
            let adds = std::slice::from_raw_parts(add_buf.0.as_ptr().cast(), add_count);
            let subs = std::slice::from_raw_parts(sub_buf.0.as_ptr().cast(), sub_count);

            let t_kernel = refresh_profile::now();

            // input_cache.bitboards = *board.bitboards();
            input_cache.board = *board.spt();

            accumulate_rows::<HS, _>(dst, base_weights, adds, subs, |vec, block_offset| {
                _mm512_store_si512(cache_acc.add(block_offset) as *mut _, vec);
            });

            if REFRESH_PROFILE {
                use refresh_profile::*;
                add(TICKS_GATHER, t_kernel - t_start);
                add(TICKS_KERNEL, now() - t_kernel);
                add(CACHED_CALLS, 1);
                add(CACHED_ROWS, (add_count + sub_count) as u64);
                add(FULL_REBUILDS, !use_cache as u64);
            }
        }

        piece_count
    }

    #[inline(always)]
    fn input_cache_slot(bucket: InputBuckets, b_reload: usize) -> usize {
        debug_assert!(b_reload <= 1, "b_reload must be 0 or 1");
        unsafe {
            std::hint::assert_unchecked(b_reload <= 1);
        }

        let (flip, offset) = bucket.flip_and_offset(b_reload);
        let cache_slot = ((offset >> 8) << 2) | ((flip & 1) << 1) | (b_reload as usize);

        debug_assert!(
            cache_slot < INPUT_CACHE_SLOTS,
            "cache_slot must be within bounds"
        );
        unsafe {
            std::hint::assert_unchecked(cache_slot < INPUT_CACHE_SLOTS);
        }

        cache_slot
    }

    fn debug_accumulator_matches(
        &self,
        ply: usize,
        board: &chess_v2::ChessGame,
        net: &Network<HS, OB>,
    ) -> bool {
        let mut fresh = AccumulatorPair::new();
        fresh.load(board, net);
        self.accumulators[ply] == fresh
    }
}

impl<const HS: usize, const OB: usize> UpdatableNnue for LazyNnue<HS, OB>
where
    [(); 2 * HS]:,
{
    #[inline(always)]
    fn make_move(&mut self, mv: NnueUpdate, board: &chess_v2::ChessGame) {
        debug_assert!(self.updates_len < LAZY_NNUE_MAX_PLY);

        // Safety: search depth is bounded far below LAZY_NNUE_MAX_PLY by
        // PV_DEPTH and the quiescence move-stack guard.
        unsafe { *self.updates.get_unchecked_mut(self.updates_len) = mv };

        if NUM_INPUT_BUCKETS > 1 {
            let b_move = !board.b_move();

            // Safety: updates_len < LAZY_NNUE_MAX_PLY and input_buckets holds LAZY_NNUE_MAX_PLY + 1.
            unsafe {
                let buckets = self.input_buckets.get_unchecked(self.updates_len);
                *self.input_buckets.get_unchecked_mut(self.updates_len + 1) =
                    buckets.with_king(b_move, board.king_sq(b_move));
            }
        }

        self.updates_len += 1;
    }

    #[inline(always)]
    fn rollback_move(&mut self) {
        let ply = self.updates_len;

        debug_assert!(ply > 0, "Cannot rollback move, no moves to rollback");

        self.updates_len = ply - 1;

        if self.applied_len > 0
            && unsafe {
                *self
                    .applied_accumulators
                    .get_unchecked(self.applied_len - 1)
            } == ply
        {
            self.applied_len -= 1;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::engine::{
        chess_v2::{ChessGame, MV_FLAGS, MV_FLAGS_CASTLE_KING, MV_FLAGS_CASTLE_QUEEN},
        tables::Tables,
    };
    use crate::util::create_move;
    use rand::{Rng, SeedableRng, rngs::StdRng};

    fn synthetic_net() -> Box<Network<1536, 8>> {
        let mut rng = StdRng::seed_from_u64(0x5EED_0001);
        let mut net = unsafe {
            let layout = std::alloc::Layout::new::<Network<1536, 8>>();
            let ptr = std::alloc::alloc_zeroed(layout) as *mut Network<1536, 8>;
            assert!(!ptr.is_null());
            Box::from_raw(ptr)
        };

        for acc in net.feature_weights.iter_mut() {
            for v in acc.vals.iter_mut() {
                *v = rng.random_range(-32..=32);
            }
        }
        for v in net.feature_bias.vals.iter_mut() {
            *v = rng.random_range(-32..=32);
        }
        for row in net.output_weights.iter_mut() {
            for v in row.iter_mut() {
                *v = rng.random_range(-64..=64);
            }
        }
        for v in net.output_bias.iter_mut() {
            *v = rng.random_range(-1000..=1000);
        }

        net
    }

    fn reference_bucket(sq: usize) -> usize {
        KING_BUCKET_LAYOUT[(sq / 8) * 4 + [0, 1, 2, 3, 3, 2, 1, 0][sq % 8]]
    }

    fn pair_in_frame(
        buckets: InputBuckets,
        spt: &[u8; 64],
        net: &Network<1536, 8>,
    ) -> AccumulatorPair<1536, 8> {
        let mut pair = AccumulatorPair {
            accs: [Accumulator::new(net); 2],
        };

        for (sq, &piece) in spt.iter().enumerate() {
            if piece != 0 {
                pair.add_piece(buckets, piece as usize, sq, net);
            }
        }

        pair
    }

    fn assert_input_cache_consistent(
        nnue: &LazyNnue<1536, 8>,
        net: &Network<1536, 8>,
        context: &str,
    ) {
        for (slot, entry) in nnue.input_cache.iter().enumerate() {
            if entry.board == [0; 64] {
                continue;
            }

            let square_of = |piece| entry.board.iter().position(|&p| p == piece).unwrap();
            let w_king = square_of(PieceIndex::WhiteKing as u8);
            let b_king = square_of(PieceIndex::BlackKing as u8);
            let buckets = InputBuckets(KING_BUCKETS_LUT[0][w_king] | KING_BUCKETS_LUT[1][b_king]);

            let sides: Vec<usize> = (0..2)
                .filter(|&side| LazyNnue::<1536, 8>::input_cache_slot(buckets, side) == slot)
                .collect();
            assert_eq!(
                sides.len(),
                1,
                "{context}: cache slot {slot} is not the slot of its stored board's frame"
            );

            assert!(
                entry.acc == pair_in_frame(buckets, &entry.board, net).accs[sides[0]],
                "{context}: cache slot {slot} (side {}) does not match its stored board",
                sides[0]
            );
        }
    }

    #[test]
    fn input_cache_slots_map_frames_one_to_one() {
        if NUM_INPUT_BUCKETS == 1 {
            return;
        }

        let nnue = LazyNnue::<1536, 8>::heap_alloc();
        let mut frame_of_slot = vec![None; nnue.input_cache.len()];
        let mut slot_of_frame = std::collections::HashMap::new();

        for side in 0..2 {
            for king_sq in 0..64 {
                let frame = (
                    side,
                    reference_bucket(king_sq ^ (56 * side)),
                    king_sq % 8 > 3,
                );

                for other_sq in [0, 27, 36, 63] {
                    let buckets = InputBuckets(
                        KING_BUCKETS_LUT[side][king_sq] | KING_BUCKETS_LUT[side ^ 1][other_sq],
                    );
                    let slot = LazyNnue::<1536, 8>::input_cache_slot(buckets, side);

                    assert!(
                        slot < frame_of_slot.len(),
                        "side {side} king {king_sq}: slot {slot} out of bounds"
                    );
                    assert_eq!(
                        *frame_of_slot[slot].get_or_insert(frame),
                        frame,
                        "slot {slot} is shared by two frames"
                    );
                    assert_eq!(
                        *slot_of_frame.entry(frame).or_insert(slot),
                        slot,
                        "frame {frame:?} maps to two slots"
                    );
                }
            }
        }

        assert_eq!(slot_of_frame.len(), 2 * 2 * NUM_INPUT_BUCKETS);
    }

    #[test]
    fn king_bucket_translation_matches_reference() {
        let feats: Vec<u32> = [0, 1, 7, 8, 63, 64, 100, 191, 383, 384, 500, 700, 767]
            .into_iter()
            .collect();

        for w_sq in 0..64usize {
            for b_sq in 0..64usize {
                let buckets = InputBuckets(KING_BUCKETS_LUT[0][w_sq] | KING_BUCKETS_LUT[1][b_sq]);

                for &wf in &feats {
                    for &bf in &feats {
                        let expected = if NUM_INPUT_BUCKETS == 1 {
                            wf << 16 | bf
                        } else {
                            let w_flip = if w_sq % 8 > 3 { 7 } else { 0 };
                            let b_flip = if b_sq % 8 > 3 { 7 } else { 0 };
                            let w = (wf ^ w_flip) + 768 * reference_bucket(w_sq) as u32;
                            let b = (bf ^ b_flip) + 768 * reference_bucket(b_sq ^ 56) as u32;
                            w << 16 | b
                        };

                        assert_eq!(
                            buckets.translate(wf << 16 | bf),
                            expected,
                            "w_sq {w_sq} b_sq {b_sq} wf {wf} bf {bf}"
                        );
                    }
                }

                for sq in 0..64u8 {
                    assert_eq!(
                        buckets.with_king(false, sq),
                        InputBuckets(KING_BUCKETS_LUT[0][sq as usize] | KING_BUCKETS_LUT[1][b_sq]),
                        "with_king(false, {sq}) from w_sq {w_sq} b_sq {b_sq}"
                    );
                    assert_eq!(
                        buckets.with_king(true, sq),
                        InputBuckets(KING_BUCKETS_LUT[0][w_sq] | KING_BUCKETS_LUT[1][sq as usize]),
                        "with_king(true, {sq}) from w_sq {w_sq} b_sq {b_sq}"
                    );
                }
            }
        }
    }

    #[test]
    fn castling_update_inverse_round_trips() {
        const FENS: [&str; 2] = [
            "r3k2r/pppppppp/8/8/8/8/PPPPPPPP/R3K2R w KQkq - 0 1",
            "r3k2r/pppppppp/8/8/8/8/PPPPPPPP/R3K2R b KQkq - 0 1",
        ];

        let net = synthetic_net();
        let tables = Tables::new();

        for fen in FENS {
            let mut board = ChessGame::new();
            board.load_fen(fen, &tables).unwrap();

            let mut list = [0u16; 256];
            let count = board.gen_moves_avx512::<false, u16>(&mut list);
            let mut castles = 0;

            for &mv in &list[..count] {
                let flags = mv & MV_FLAGS;
                if flags != MV_FLAGS_CASTLE_KING && flags != MV_FLAGS_CASTLE_QUEEN {
                    continue;
                }

                let mut after = board.clone();
                let update = unsafe { after.make_move_nnue(mv, &tables) };
                let Some(NnueUpdate::AddAddSubSub((add1, add2, sub1, sub2))) = update else {
                    panic!("castle {mv:#06x} in {fen} gave {update:?}");
                };
                castles += 1;

                for buckets in [
                    InputBuckets::from_board(&board),
                    InputBuckets::from_board(&after),
                ] {
                    let before_acc = pair_in_frame(buckets, board.spt(), &net);
                    let after_acc = pair_in_frame(buckets, after.spt(), &net);

                    let mut made = AccumulatorPair::<1536, 8>::new();
                    made.apply_from_noinline(
                        buckets,
                        &before_acc,
                        [add1, add2],
                        [sub1, sub2],
                        &net,
                    );
                    assert!(
                        made == after_acc,
                        "make castle {mv:#06x} in {fen}, {buckets:?}"
                    );

                    let mut unmade = AccumulatorPair::<1536, 8>::new();
                    unmade.apply_from_noinline(
                        buckets,
                        &after_acc,
                        [sub1, sub2],
                        [add1, add2],
                        &net,
                    );
                    assert!(
                        unmade == before_acc,
                        "unmake castle {mv:#06x} in {fen}, {buckets:?}"
                    );
                }
            }

            assert_eq!(castles, 2, "both castles must be legal in {fen}");
        }
    }

    #[test]
    fn one_side_refresh_catches_up_across_frame_round_trip() {
        const CASES: [(&[&str], u64); 2] = [
            (&["d3e3", "d6e6", "e3f3", "e6d6"], W_INPUT_BUCKET_MASK >> 16),
            (&["d3e3", "d6e6", "e3d3"], W_INPUT_BUCKET_MASK),
        ];

        let net = synthetic_net();
        let tables = Tables::new();

        for (moves, unchanged_mask) in CASES {
            let mut board = ChessGame::new();
            board
                .load_fen("8/8/3k4/8/8/3K4/8/8 w - - 0 1", &tables)
                .unwrap();

            let mut nnue = LazyNnue::<1536, 8>::heap_alloc();
            nnue.load(&board, &net);

            for &uci in moves {
                let mv = board.fix_move(create_move(uci));
                let update = unsafe { board.make_move_nnue(mv, &tables) }.unwrap();
                nnue.make_move(update, &board);
            }

            let ply = moves.len();

            if NUM_INPUT_BUCKETS > 1 {
                let root = nnue.input_buckets[0].0;
                let diff = root ^ nnue.input_buckets[ply].0;
                assert!(
                    diff & unchanged_mask == 0 && diff & !unchanged_mask != 0,
                    "{moves:?}: only the other side may change frame"
                );
                assert!(
                    nnue.input_buckets[1..ply]
                        .iter()
                        .any(|b| (b.0 ^ root) & unchanged_mask != 0),
                    "{moves:?}: the unchanged side must leave its frame inside the window"
                );
            }

            let e = nnue.evaluate(&net, &board, 0);

            let mut fresh = AccumulatorPair::<1536, 8>::new();
            fresh.load(&board, &net);

            assert!(
                nnue.accumulators[ply] == fresh,
                "{moves:?}: accumulator mismatch"
            );
            assert_eq!(
                e,
                net.evaluate(
                    &fresh.accs[board.b_move() as usize],
                    &fresh.accs[!board.b_move() as usize],
                    0
                ),
                "{moves:?}: eval mismatch"
            );

            assert_input_cache_consistent(&nnue, &net, &format!("{moves:?}"));
        }
    }

    #[test]
    fn refresh_reads_input_cache_only_below_piece_count() {
        if NUM_INPUT_BUCKETS == 1 {
            return;
        }

        const FENS: [&str; 4] = [
            "8/pppp4/3k4/8/8/3K4/PPPP4/8 w - - 0 1",
            "8/pppp4/3k4/8/8/8/PPPP4/6K1 w - - 0 1",
            "8/pppp4/5k2/8/8/3K4/PPPP4/8 w - - 0 1",
            "8/pppp4/5k2/8/8/8/PPPP4/6K1 w - - 0 1",
        ];

        let net = synthetic_net();
        let tables = Tables::new();

        for fen in FENS {
            check_refresh_cache_threshold(fen, &net, &tables);
        }
    }

    fn check_refresh_cache_threshold(fen: &str, net: &Network<1536, 8>, tables: &Tables) {
        let mut board = ChessGame::new();
        board.load_fen(fen, tables).unwrap();

        let current = *board.spt();
        let piece_count = current.iter().filter(|&&p| p != 0).count();
        let buckets = InputBuckets::from_board(&board);
        let fresh = pair_in_frame(buckets, &current, net);

        let mut adds_and_subs = current;
        adds_and_subs[8] = 0;
        adds_and_subs[24] = PieceIndex::WhitePawn as u8;
        adds_and_subs[39] = PieceIndex::BlackKnight as u8;

        let king_only = current.map(|p| p * (p == PieceIndex::WhiteKing as u8) as u8);

        let mut crowded = current;
        crowded[24..40].fill(PieceIndex::BlackPawn as u8);

        let mut replaced = current;
        replaced[8..12].fill(PieceIndex::WhiteKnight as u8);
        replaced[48] = PieceIndex::BlackKnight as u8;

        let cases = [
            ("zero diff", current, true),
            ("adds and subs", adds_and_subs, true),
            ("diff n - 1", king_only, true),
            ("empty entry, diff n", [0; 64], false),
            ("replaced pieces, diff n", replaced, false),
            ("diff > n", crowded, false),
        ];

        for side in 0..2 {
            let slot = LazyNnue::<1536, 8>::input_cache_slot(buckets, side);
            let offset: [i16; 1536] = std::array::from_fn(|i| (i % 7) as i16 + 1 + 8 * side as i16);

            for (name, entry_board, reads_cache) in cases {
                let diff: usize = entry_board
                    .iter()
                    .zip(&current)
                    .filter(|(a, b)| a != b)
                    .map(|(&a, &b)| (a != 0) as usize + (b != 0) as usize)
                    .sum();
                assert_eq!(diff < piece_count, reads_cache, "{fen}, {name}: premise");

                let mut nnue = LazyNnue::<1536, 8>::heap_alloc();
                let entry = &mut nnue.input_cache[slot];
                entry.board = entry_board;
                entry.acc = pair_in_frame(buckets, &entry_board, net).accs[side];
                for (v, o) in entry.acc.vals.iter_mut().zip(&offset) {
                    *v = v.wrapping_add(*o);
                }

                nnue.refresh_accumulator_cached(1, buckets, &board, side == 1, net);

                let mut expected = fresh.accs[side];
                if reads_cache {
                    for (v, o) in expected.vals.iter_mut().zip(&offset) {
                        *v = v.wrapping_add(*o);
                    }
                }

                assert!(
                    nnue.accumulators[1].accs[side] == expected,
                    "{fen}, side {side}, {name}: refreshed accumulator"
                );
                assert!(
                    nnue.input_cache[slot].acc == expected,
                    "{fen}, side {side}, {name}: entry accumulator"
                );
                assert_eq!(
                    nnue.input_cache[slot].board, current,
                    "{fen}, side {side}, {name}: entry board"
                );
            }
        }
    }

    #[test]
    fn lazy_nnue_matches_fresh_accumulators() {
        const FENS: [&str; 7] = [
            "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1",
            "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1",
            "8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1",
            "r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1",
            "rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8",
            "8/4k3/8/3P4/8/8/4K3/8 w - - 0 1",
            "8/8/3k4/8/8/4K3/8/8 w - - 0 1",
        ];
        const STEPS: usize = 20_000;

        let net = synthetic_net();
        let tables = Tables::new();
        let mut rng = StdRng::seed_from_u64(0x5EED_0002);

        for fen in FENS {
            let mut board = ChessGame::new();
            board.load_fen(fen, &tables).unwrap();

            let mut nnue = LazyNnue::<1536, 8>::heap_alloc();
            nnue.load(&board, &net);

            let mut stack: Vec<(ChessGame, bool)> = Vec::new();
            let mut evals = 0usize;
            let mut evals_off_root = 0usize;
            let mut reroots = 0usize;

            for step in 0..STEPS {
                if rng.random::<f64>() < 0.002 {
                    for &(_, was_null) in stack.iter() {
                        if !was_null {
                            nnue.rollback_move();
                        }
                    }
                    stack.clear();
                    nnue.load(&board, &net);
                    reroots += 1;
                }

                let mut legal: Vec<(ChessGame, NnueUpdate)> = Vec::new();
                let mut list = [0u16; 256];
                let count = board.gen_moves_avx512::<false, u16>(&mut list);
                for &mv in &list[..count] {
                    let mut c = board.clone();
                    let u = unsafe { c.make_move_nnue(mv, &tables) };
                    if let Some(u) = u {
                        if !c.in_check(&tables, !c.b_move()) {
                            legal.push((c, u));
                        }
                    }
                }

                let undo = !stack.is_empty()
                    && (stack.len() >= 24 || legal.is_empty() || rng.random::<f64>() < 0.35);

                if undo {
                    let (saved, was_null) = stack.pop().unwrap();
                    if !was_null {
                        nnue.rollback_move();
                    }
                    board = saved;
                } else if legal.is_empty() {
                    break;
                } else if rng.random::<f64>() < 0.05 && !board.in_check(&tables, board.b_move()) {
                    stack.push((board.clone(), true));
                    board.make_null_move(&tables);
                } else {
                    let idx = rng.random_range(0..=legal.len() - 1);
                    let (c, u) = legal.swap_remove(idx);
                    stack.push((board.clone(), false));
                    board = c;
                    nnue.make_move(u, &board);
                }

                if rng.random::<f64>() < 0.5 {
                    let bucket = ((board.occupancy().count_ones() - 2) / 4) as u8;
                    let e = nnue.evaluate(&net, &board, bucket);
                    evals += 1;
                    if nnue.input_buckets[nnue.updates_len] != nnue.input_buckets[0] {
                        evals_off_root += 1;
                    }

                    let mut fresh = AccumulatorPair::<1536, 8>::new();
                    fresh.load(&board, &net);

                    assert!(
                        nnue.accumulators[nnue.updates_len] == fresh,
                        "accumulator mismatch: fen {fen} step {step} history {}",
                        stack.len()
                    );

                    let stm = &fresh.accs[board.b_move() as usize];
                    let ntm = &fresh.accs[!board.b_move() as usize];

                    assert_eq!(
                        e,
                        net.evaluate(stm, ntm, bucket),
                        "eval mismatch: fen {fen} step {step} history {}",
                        stack.len()
                    );

                    if NUM_INPUT_BUCKETS > 1 {
                        assert!(
                            nnue.input_buckets[nnue.updates_len]
                                == InputBuckets::from_board(&board),
                            "input bucket state mismatch: fen {fen} step {step} history {}",
                            stack.len()
                        );
                    }

                    if evals % 16 == 0 {
                        assert_input_cache_consistent(
                            &nnue,
                            &net,
                            &format!("fen {fen} step {step}"),
                        );
                    }
                }
            }

            assert_input_cache_consistent(&nnue, &net, &format!("fen {fen} end"));

            println!(
                "fen {fen}: evaluations {evals}, evaluations with bucket state != root {evals_off_root}, re-roots {reroots}"
            );
        }
    }
}
